# ---------------------------------------------------------------------------
# 02-limpieza.R — de los csv de molinetes a un panel estación × día.
#
# Problemas del origen, encontrados a mano (ver notas/bitacora_01.md):
#   - cada línea viene citada entera: "FECHA;DESDE;...", así que un parser que
#     respete comillas lee una sola columna. Se lee con quote = "".
#   - el separador es ";" en todos los archivos.
#   - encoding MEZCLADO entre archivos: algunos UTF-8, otros Latin-1. Leerlos
#     todos igual rompe SAENZ PEÑA y AGÜERO y las parte en dos estaciones.
#   - 3 archivos cambian el ORDEN de columnas (Estacion antes de Molinete),
#     así que se selecciona por nombre y nunca por posición.
#   - algunos archivos de 2025 mezclan %d/%m/%Y y %m/%d/%Y DENTRO del mismo
#     archivo. Parsear con un formato solo no falla: corre en silencio los días
#     1 al 12 a otros meses. El mes del nombre del archivo desempata.
#   - el sufijo de línea es un punto, "Independencia.C", y es ruido: el mismo
#     molinete físico aparece bajo las dos etiquetas en meses distintos, ida y
#     vuelta. Se unifica sacando "[ .][A-Z]$" (viene con punto o con espacio).
#   - columnas extra (fuente, origen) en 5 archivos: se ignoran.
#   - filas y estaciones basura: ver descartar abajo.
#
# Se agrega ADENTRO del loop. Las 50 millones de filas no se cargan juntas.
# ---------------------------------------------------------------------------

library(tidyverse)
library(janitor)
library(data.table)


archivos <- list.files("data", "\\.csv$", recursive = TRUE, full.names = TRUE) |>
  str_subset("molinete") |>
  str_subset("-PM-", negate = TRUE) |>      # Saco premetro
  str_subset("processed", negate = TRUE)    # saco el archivo guardado de tests

# Estaciones a descartar
descartar <- tribble(
  ~linea,   ~estacion,
  "PRUEBA", "PRUEBA", 
  "H",      "N D",    
  "H",      "NULL",   
  "B",      "LORIA",
  "C",      "LORIA",
  "D",      "LORIA",
  "E",      "LORIA",
  "H",      "LORIA"
)

# Chequeo los encabezados distintos
encabezados <- tibble(
  archivo = basename(archivos),
  header  = map_chr(archivos, ~ readLines(.x, n = 1, warn = FALSE))
)
unique(encabezados$header)

dir.create("scripts/salidas", showWarnings = FALSE, recursive = TRUE)
write_csv(encabezados, "scripts/salidas/encabezados.csv")


resultados <- map(archivos, function(a) {
  periodo <- str_extract(basename(a), "^[0-9]{6}")

  # El encoding varía entre archivos. 
  enc <- if (all(validUTF8(readLines(a, n = 5000, warn = FALSE)))) "UTF-8" else "Latin-1"

  crudo <- fread(a, sep = ";", quote = "", fill = TRUE, encoding = enc,
                 colClasses = "character", showProgress = FALSE) |>
    as_tibble() |>
    clean_names() |>
    select(any_of(c("fecha", "desde", "linea", "estacion", "molinete",
                    "pax_pagos", "pax_pases_pagos", "pax_franq", "pax_total")))
  
  faltantes <- setdiff(
    c("desde", "molinete", "pax_pagos", "pax_pases_pagos", "pax_franq"),
    names(crudo)
  )
  crudo[faltantes] <- NA_character_

  # Las fechas se resuelven sobre los valores distintos del archivo de cada mes
  # Hay formatos distintos, "elijo" el mejor disponible cotejando con el periodo del archivo.
  fechas <- crudo |>
    count(texto = str_remove(fecha, '^"'), name = "filas") |>
    mutate(
      d = dmy(texto, quiet = TRUE),
      m = mdy(texto, quiet = TRUE),
      y = ymd(texto, quiet = TRUE),
      fecha_ok = case_when(
        !is.na(periodo) & format(d, "%Y%m") == periodo ~ d,
        !is.na(periodo) & format(m, "%Y%m") == periodo ~ m,
        !is.na(periodo) & format(y, "%Y%m") == periodo ~ y,
        is.na(periodo) & !is.na(d) ~ d,
        is.na(periodo) & !is.na(y) ~ y
      ),
      archivo = basename(a),
      periodo = periodo
    )

  limpio <- crudo |>
    mutate(texto = str_remove(fecha, '^"')) |>
    left_join(select(fechas, texto, fecha_ok), by = "texto") |>
    filter(!is.na(fecha_ok)) |> # Ojo con este que es peligroso y puede esconder errores, contrastar contra fechas.
    mutate(
      linea    = str_to_upper(stringi::stri_trans_general(linea, "Latin-ASCII")),
      linea    = str_remove(linea, "^LIN(EA)?[ _]?(SUBTE[ _]?)?"),
      linea    = str_squish(str_remove_all(linea, "[^A-Z0-9 ]")),
      estacion = str_to_upper(stringi::stri_trans_general(estacion, "Latin-ASCII")),
      estacion = str_remove(estacion, "[ .][ABCDEH]$"),   # sufijo de línea, con punto o espacio
      estacion = str_squish(str_replace_all(estacion, "[^A-Z0-9]", " ")),
      # 2022: 202203-ABC y 202209-DEH mezclan UTF-8 y Latin-1 adentro del
      # archivo; ningún encoding los lee enteros. Se unifican acá, antes de sumar.
      estacion = recode(estacion, "SAENZ PE A" = "SAENZ PENA", "AG ERO" = "AGUERO"),
      across(c(pax_pagos, pax_pases_pagos, pax_franq, pax_total),
             ~ as.numeric(str_remove_all(.x, "[^0-9]")))
    ) |>
    select(-fecha, -texto) |>        # la fecha en texto ya no sirve
    rename(fecha = fecha_ok)

  panel <- limpio |>
    group_by(linea, estacion, fecha) |>
    summarise(
      pax             = sum(pax_total, na.rm = TRUE),
      pax_pagos       = sum(pax_pagos, na.rm = TRUE),
      pax_pases_pagos = sum(pax_pases_pagos, na.rm = TRUE),
      pax_franq       = sum(pax_franq, na.rm = TRUE),
      molinetes       = n_distinct(molinete),
      franjas         = n_distinct(desde),
      filas           = n(),
      .groups = "drop"
    ) |>
    mutate(archivo = basename(a))

  molinetes <- limpio |>
    group_by(linea, estacion, molinete, fecha) |>
    summarise(pax = sum(pax_total, na.rm = TRUE),
              franjas = n_distinct(desde),
              .groups = "drop")

  message("  ", basename(a), " [", enc, "]: ", nrow(panel), " estación-día")

  list(panel = panel, molinetes = molinetes, fechas = fechas)
})

panel_x_archivo <- map_dfr(resultados, "panel")
molinete_dia    <- map_dfr(resultados, "molinetes")
fechas          <- map_dfr(resultados, "fechas")

write_csv(fechas, "scripts/salidas/fechas.csv")

# Panel ---------------------------------------------------------------------
panel <- panel_x_archivo |>
  anti_join(descartar, by = c("linea", "estacion")) |> # Descarto estaciones no válidas
  filter(!linea %in% c("PM", "PRUEBA")) |> # Por si las quedó algo de PreMetro.
  group_by(linea, estacion, fecha) |>
  summarise(
    across(c(pax, pax_pagos, pax_pases_pagos, pax_franq,
             molinetes, franjas, filas), sum),
    n_archivos = n(),
    .groups = "drop"
  ) 

molinete_dia <- molinete_dia |>
  anti_join(descartar, by = c("linea", "estacion")) |>
  filter(!linea %in% c("PM", "PRUEBA"))

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
write_csv(panel, "data/processed/molinetes_diario.csv")
write_csv(molinete_dia, "data/processed/molinete_dia.csv")

# Controles -----------------------------------------------------------------

sin_resolver <- fechas |> filter(is.na(fecha_ok)) # Solo filas que realmente eran NA y un par extra
# Aclaracion sobre los NA, son del archivo 202501-DEH que por el FILL = T y/o problema con Quotes ""
# genera 82304 filas extra vacías. no estamos perdiendo datos.  

arregladas <- fechas |>
  filter(!is.na(periodo), !is.na(d), format(d, "%Y%m") != periodo)

suma_cierra <- panel |>
  summarise(cierra = sum(pax_pagos + pax_pases_pagos + pax_franq == pax),
            total  = n())

# Si el encoding quedó bien, ningún nombre de estación tiene dígitos adentro
encoding_roto <- panel |>
  distinct(linea, estacion) |>
  filter(str_detect(estacion, "[0-9]"), estacion != "9 DE JULIO")

estaciones_x_linea <- panel |>
  distinct(linea, estacion) |>
  count(linea, name = "estaciones") |> 
  janitor::adorn_totals()

print(estaciones_x_linea) # Total deberia dar 90

