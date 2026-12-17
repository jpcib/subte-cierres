# ---------------------------------------------------------------------------
# 02-limpieza.R — de los csv de molinetes a un panel estación × día.
#
# Los archivos no vienen iguales entre años: delimitador ";" o ",",
# LINEA/linea, pax_TOTAL/total, PAX_FREQ/pax_franq, fechas en dd/mm/aaaa o
# aaaa-mm-dd, y filas sin fecha.
# ---------------------------------------------------------------------------


library(tidyverse)
library(janitor)
library(data.table)

archivos <- list.files("data", "\\.csv$", recursive = TRUE, full.names = TRUE) |>
  str_subset("molinete")

encabezados <- tibble(
  archivo = basename(archivos),
  header  = map_chr(archivos, ~ readLines(.x, n = 1, warn = FALSE))
)

dir.create("notas")
write_csv(encabezados, "notas/encabezados.csv")

# Lectura -------------------------------------------------------------------

crudo <- map_dfr(archivos, function(a) {
  fread(a, sep = ";", quote = "", fill = TRUE, encoding = "Latin-1",
        colClasses = "character", showProgress = FALSE) |>
    as_tibble() |>
    clean_names() |>
    select(any_of(c("fecha", "desde", "linea", "estacion", "molinete",
                    "pax_pagos", "pax_pases_pagos", "pax_franq", "pax_total"))) |>
    mutate(archivo = basename(a))
})

# faltantes <- setdiff(
#   c("desde", "molinete", "pax_pagos", "pax_pases_pagos", "pax_franq"),
#   names(crudo)
# )
# crudo[faltantes] <- NA_character_

# Fechas --------------------------------------------------------------------

fechas <- crudo |>
  distinct(archivo, texto = str_remove(fecha, '^"')) |>
  mutate(
    periodo = str_extract(archivo, "^[0-9]{6}"),
    d       = dmy(texto, quiet = TRUE),
    m       = mdy(texto, quiet = TRUE),
    y       = ymd(texto, quiet = TRUE),
    fecha_ok = case_when(
      !is.na(periodo) & format(d, "%Y%m") == periodo ~ d,
      !is.na(periodo) & format(m, "%Y%m") == periodo ~ m,
      !is.na(periodo) & format(y, "%Y%m") == periodo ~ y,
      is.na(periodo) & !is.na(d) ~ d,
      is.na(periodo) & !is.na(y) ~ y
    )
  )

write_csv(fechas, "notas/fechas.csv")

datos <- crudo |>
  mutate(texto = str_remove(fecha, '^"')) |>
  select(-fecha) |>
  left_join(select(fechas, archivo, texto, fecha = fecha_ok),
            by = c("archivo", "texto")) |>
  mutate(
    linea    = str_to_upper(stringi::stri_trans_general(linea, "Latin-ASCII")),
    linea    = str_remove(linea, "^LIN(EA)?[ _]?(SUBTE[ _]?)?"),
    linea    = str_squish(str_remove_all(linea, "[^A-Z0-9 ]")),
    estacion = str_to_upper(stringi::stri_trans_general(estacion, "Latin-ASCII")),
    estacion = str_squish(str_replace_all(estacion, "[^A-Z0-9]", " ")),
    across(c(pax_pagos, pax_pases_pagos, pax_franq, pax_total),
           ~ as.numeric(str_remove_all(.x, "[^0-9]")))
  )

# Controles -----------------------------------------------------------------

fuera_de_mes <- datos |>
  filter(!is.na(fecha), !is.na(archivo)) |>
  count(periodo = str_extract(archivo, "^[0-9]{6}"),
        mes = format(fecha, "%Y%m")) |>
  filter(!is.na(periodo), periodo != mes)

arruinadas <- fechas |>
  filter(!is.na(periodo), !is.na(d), format(d, "%Y%m") != periodo)

suma_cierra <- datos |>
  filter(!is.na(pax_total)) |>
  count(cierra = pax_pagos + pax_pases_pagos + pax_franq == pax_total)

# Panel ---------------------------------------------------------------------

panel <- datos |>
  filter(!is.na(fecha)) |>
  group_by(linea, estacion, fecha) |>
  summarise(
    pax       = sum(pax_total, na.rm = TRUE),
    pax_pagos = sum(pax_pagos, na.rm = TRUE),
    molinetes = n_distinct(molinete),
    franjas   = n_distinct(desde),
    .groups = "drop"
  )

dir.create("data/processed", showWarnings = FALSE, recursive = TRUE)
write_csv(panel, "data/processed/molinetes_diario.csv")
