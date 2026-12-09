# Etapa 3, v2: cuando la estación reabre, ¿vuelve la misma cantidad de gente?
# Reemplaza al 05. Por qué, y los números, en la bitácora de notas/.
#
# Un solo estimador, cociente de cocientes contra estaciones de control en las
# mismas fechas:
#
#   recuperado = (estación post / estación pre) / (control post / control pre)
#
# Las mismas fechas de los dos lados se llevan estacionalidad, día de la
# semana, feriados y macro sin modelarlas. Sale el contrafáctico de red del 05
# (f, índice estacional por línea, ratio_otras): en el `local` del 05 f se
# cancelaba entera, y el total diario de red se rompe cuando falta una línea.
# Bitácora, "f se cancela" y "El hueco de la D".

library(tidyverse)
library(sf)
options(scipen = 999)
presencia <- read_csv("data/processed/presencia.csv")
episodios <- read_csv("data/processed/episodios.csv")

serie <- presencia |>
  filter(presente) |>
  select(linea, estacion, estacion_id, fecha, pax)

ini_serie <- min(serie$fecha)
fin_serie <- max(serie$fecha)


# Setup ------------------------------------------------------------------

estaciones <- st_read("data/estaciones-de-subte.geojson", quiet = TRUE) |>
  janitor::clean_names() |>
  st_transform(5347)

ids <- st_drop_geometry(estaciones) |> select(id, linea, estacion)

distancias <- st_distance(estaciones) |>
  as.numeric() |>
  matrix(nrow = nrow(estaciones), dimnames = list(estaciones$id, estaciones$id)) |>
  as_tibble(rownames = "estacion_id") |>
  pivot_longer(-estacion_id, names_to = "otra_id", values_to = "metros") |>
  mutate(across(c(estacion_id, otra_id), as.integer), metros = round(metros)) |>
  filter(estacion_id != otra_id) |>
  left_join(select(ids, estacion_id = id, linea), by = "estacion_id") |>
  left_join(select(ids, otra_id = id, otra_linea = linea), by = "otra_id") |>
  mutate(misma_linea = linea == otra_linea)

largos_ep  <- filter(episodios, dias >= 7)
terminados <- largos_ep |> filter(hasta < fin_serie - 2) |> arrange(desde)

ventana <- 28  # días previos al cierre
largo   <- 60  # ventana post. Sin rampa: bitácora, 2026-12-08
semanas <- 24


# El estimador -----------------------------------------------------------

# Matriz estación × día, NA donde la estación no midió. Las medias por tramo
# salen de acá y no de filtrar la serie: el barrido del placebo son miles de
# llamadas.
stopifnot(anyDuplicated(select(serie, estacion_id, fecha)) == 0)
fechas_panel <- seq(ini_serie, fin_serie, by = "day")
est_panel    <- sort(unique(serie$estacion_id))
mat <- matrix(NA_real_, length(est_panel), length(fechas_panel),
              dimnames = list(est_panel, as.character(fechas_panel)))
mat[cbind(as.character(serie$estacion_id), as.character(serie$fecha))] <- serie$pax

# Media diaria por estación sobre los días que midió. Por estación y no total
# de red: una estación o una línea que falta unos días no le cambia la cuenta
# a las demás.
media_en <- function(fechas) {
  f <- as.character(fechas[fechas >= ini_serie & fechas <= fin_serie])
  m <- rowMeans(mat[, f, drop = FALSE], na.rm = TRUE)
  replace(m, is.nan(m), NA)
}

medias <- function(pre, vent) tibble(estacion_id = est_panel, pre = media_en(pre), x = media_en(vent))

estimar <- function(ev, pre, vent, detalle = FALSE) {
  m   <- medias(pre, vent)
  own <- filter(m, estacion_id == ev$estacion_id)
  if (nrow(own) == 0 || is.na(own$pre)) return(tibble())
  nivel   <- coalesce(own$x, 0)  # cerrada en la ventana: nivel 0, no NA
  medidos <- sum(!is.na(mat[as.character(ev$estacion_id),
                            as.character(vent[vent >= ini_serie & vent <= fin_serie])]))

  # Otros cierres de 7 días o más con algún día adentro de las ventanas. Ni
  # ellas ni sus vecinas a 1000 m sirven de control: están cerradas o
  # absorbiendo.
  fechas <- c(pre, vent)
  otros  <- largos_ep |>
    filter(estacion_id != ev$estacion_id) |>
    filter(map2_lgl(desde, hasta, \(a, b) any(fechas >= a & fechas <= b)))
  excluidas <- c(otros$estacion_id,
                 distancias |> filter(estacion_id %in% otros$estacion_id, metros <= 1000) |> pull(otra_id))

  d  <- distancias |> filter(estacion_id == ev$estacion_id) |> select(otra_id, metros, misma_linea)
  mm <- m |> filter(!is.na(pre), !is.na(x)) |> inner_join(d, by = c(estacion_id = "otra_id"))

  # control principal: la banda de 1500 a 3000 m. El de la misma línea a más
  # de 1500 m va al lado como chequeo de estacionalidad por línea.
  ctl_lejos <- filter(mm, between(metros, 1500, 3000), !estacion_id %in% excluidas)
  ctl_linea <- filter(mm, misma_linea, metros > 1500, !estacion_id %in% excluidas)
  if (nrow(ctl_lejos) == 0) return(tibble())

  # Vecinas y anillo con la misma exclusión que el control: una vecina que
  # absorbe de otro cierre no le suma a este. Bitácora, "Revisión externa".
  # `vec_todas` es la versión anterior, que solo sacaba a las cerradas, para
  # ver cuánto movía.
  # cada radio se define una vez: el filtro y el NA/0 de exceso() usan el mismo
  r_vec     <- \(m) m <= 1000
  r_anillo  <- \(m) m > 1000 & m < 1500
  vec       <- filter(mm, r_vec(metros), !estacion_id %in% excluidas)
  vec_todas <- filter(mm, r_vec(metros), !estacion_id %in% otros$estacion_id)
  anillo    <- filter(mm, r_anillo(metros), !estacion_id %in% excluidas)

  control     <- sum(ctl_lejos$x) / sum(ctl_lejos$pre)
  control_med <- median(ctl_lejos$x / ctl_lejos$pre)  # robustez: sin peso por volumen
  esperado    <- own$pre * control

  # Con detalle = TRUE, la tabla por estación a menos de 1500 m en vez del
  # resumen: para la absorción por banda de distancia y para testear la regla
  # de exclusión. otro_en_base / otro_en_vent: la estación está cerrada o a
  # 1000 m o menos de un cierre ajeno que cae en la base o en la ventana.
  if (detalle) {
    cerca_de <- function(o) {
      c(o$estacion_id, distancias |> filter(estacion_id %in% o$estacion_id, metros <= 1000) |> pull(otra_id))
    }
    en <- function(f) filter(otros, map2_lgl(desde, hasta, \(a, b) any(f >= a & f <= b)))
    # afuera del mutate: adentro, `pre` es la columna de medias y no las fechas
    en_base <- cerca_de(en(pre))
    en_vent <- cerca_de(en(vent))
    return(mm |>
      filter(metros < 1500) |>
      mutate(estacion = ev$estacion, desde = ev$desde, esperado,
             esperado_est = pre * control,
             exceso       = x - esperado_est,
             cerrada      = estacion_id %in% otros$estacion_id,
             excluida     = estacion_id %in% excluidas,
             otro_en_base = estacion_id %in% en_base,
             otro_en_vent = estacion_id %in% en_vent) |>
      select(estacion, desde, estacion_id, metros, esperado, esperado_est, exceso,
             cerrada, excluida, otro_en_base, otro_en_vent))
  }

  # Sin estaciones en el radio la absorción es cero: no hay dónde entrar. Con
  # estaciones pero todas excluidas no se sabe: NA. Excluidas en parte, la
  # suma de las que quedan es un piso.
  exceso <- function(v, radio) {
    if (nrow(v) > 0) return(sum(v$x - v$pre * control) / esperado)
    if (any(radio(d$metros))) NA_real_ else 0
  }

  tibble(estacion = ev$estacion, linea = ev$linea, desde = ev$desde, hasta = ev$hasta,
         dias = ev$dias, dias_tramo = length(vent), medidos,
         # días entre el centro de la base y el centro de la ventana medida, sin
         # signo: en el placebo la ventana va antes de la base
         gap = abs(as.numeric(mean(vent) - mean(pre))),
         base = own$pre, nivel,
         crudo            = nivel / own$pre,
         control, control_linea = sum(ctl_linea$x) / sum(ctl_linea$pre),
         n_lejos = nrow(ctl_lejos), n_linea = nrow(ctl_linea),
         # peso de la estación más grande del control
         peso_max         = max(ctl_lejos$pre) / sum(ctl_lejos$pre),
         recuperado       = nivel / esperado,
         recuperado_linea = nivel / (own$pre * control_linea),
         recuperado_med   = nivel / (own$pre * control_med),
         # exceso de las vecinas sobre su propio esperado, y el mismo exceso en
         # entradas de la estación cerrada
         n_vec = nrow(vec), n_vec_todas = nrow(vec_todas),
         vecinas_pct      = if (nrow(vec) > 0) sum(vec$x) / (sum(vec$pre) * control) - 1 else NA_real_,
         absorbe_1000     = exceso(vec, r_vec),
         absorbe_todas    = exceso(vec_todas, r_vec),
         absorbe_anillo   = exceso(anillo, r_anillo),
         # otro cierre a menos de 1500 m adentro de alguna ventana
         sucio            = any(d$metros[d$otra_id %in% otros$estacion_id] <= 1500))
}

# Suma en entradas sobre eventos, en vez de mediana de cocientes. La absorción
# por evento está apalancada: una estación chica con vecinas grandes convierte
# 1% de ruido en las vecinas en 20 puntos de la cerrada.
# Solo eventos con vecinas y anillo medibles, así déficit y absorción salen
# del mismo conjunto.
agregar <- function(df, por) {
  df |>
    filter(!is.na(absorbe_1000), !is.na(absorbe_anillo)) |>
    mutate(esperado = base * control) |>
    summarise(n = n(),
              deficit_agr = sum(esperado - nivel) / sum(esperado),
              vecinas_agr = sum(absorbe_1000 * esperado) / sum(esperado),
              todas_agr   = sum(absorbe_todas * esperado) / sum(esperado),
              anillo_agr  = sum(absorbe_anillo * esperado) / sum(esperado),
              .by = {{ por }})
}

previa <- function(ev, v = ventana) seq(ev$desde - v, ev$desde - 1, by = "day")

# los mismos tramos de gap para el placebo y para la curva. Un gap más allá
# del último corte frena en vez de volver NA: con la próxima bajada hay que
# revisar los cortes y si el placebo llega a cubrirlo.
tramo_gap <- function(g) {
  t <- cut(g, c(0, 60, 120, 180, 240, 300, 380))
  stopifnot("gap fuera de los tramos del placebo" = !anyNA(t[!is.na(g)]))
  t
}

nrow(terminados)  # 20. Facultad de Medicina se cae sola: su pre está adentro del cierre de la D


# 1. ¿El estimador pasa el placebo? --------------------------------------
# Semanas previas al cierre contra la base: sin tratamiento tiene que dar 1.
# Hasta la -52, para cubrir la misma distancia entre base y ventana que usa
# la curva. Solo ventanas limpias y con la estación midiendo: el placebo
# valida la deriva, la contaminación es otro asunto. Bitácora, "El control
# local pasa el placebo".

placebo_con <- function(v, hasta_sem = 52, limpias = TRUE) {
  map_dfr(seq_len(nrow(terminados)), function(k) {
    ev  <- terminados[k, ]
    pre <- previa(ev, v)
    if (min(pre) < ini_serie) return(tibble())
    map_dfr((ceiling(v / 7) + 1):hasta_sem, function(w) {
      vent <- seq(ev$desde - 7 * w, ev$desde - 7 * w + 6, by = "day")
      if (min(vent) < ini_serie) return(tibble())
      estimar(ev, pre, vent) |> mutate(semana = -w, ventana = v)
    })
  }) |>
    filter(!limpias | !sucio, medidos >= 5) |>
    mutate(tramo = tramo_gap(gap))
}

placebo <- placebo_con(ventana)

# por tramo de gap: ¿el estimador deriva con la distancia?
placebo |>
  summarise(n = n(), eventos = n_distinct(estacion, desde), rec_med = median(recuperado),
            rec_linea_med = median(recuperado_linea), rec_robusto_med = median(recuperado_med),
            desvio_crudo = median(abs(crudo - 1)), desvio_lejos = median(abs(recuperado - 1)),
            desvio_linea = median(abs(recuperado_linea - 1)), vecinas_med = median(vecinas_pct, na.rm = TRUE),
            .by = tramo) |>
  arrange(tramo) |>
  print(n = Inf)

# Banda por tramo remuestreando eventos y no evento-semanas: las semanas de un
# mismo evento no son independientes. Bitácora, "Segunda revisión externa".
set.seed(2026)
eventos_placebo <- distinct(placebo, estacion, desde)
map_dfr(1:1000, function(i) {
  eventos_placebo |>
    slice_sample(prop = 1, replace = TRUE) |>
    inner_join(placebo, by = c("estacion", "desde"), relationship = "many-to-many") |>
    summarise(rec_med = median(recuperado), .by = tramo) |>
    mutate(rep = i)
}) |>
  summarise(lo = quantile(rec_med, .05), hi = quantile(rec_med, .95), .by = tramo) |>
  arrange(tramo)

# el tramo de 180 a 240 días, evento por evento: ¿lo mueve uno o todos?
placebo |>
  filter(tramo == "(180,240]") |>
  summarise(semanas = n(), rec_med = median(recuperado), rec_linea_med = median(recuperado_linea),
            gap_min = min(gap), gap_max = max(gap), .by = c(estacion, desde))

# test: si el pico de 180 a 240 es verano y no distancia, el placebo por mes
# de la ventana lee alto en dic-feb a cualquier gap. Y con verano en la base
# tendría que leer bajo. Bitácora, "Tercera revisión", sigue.
placebo_mes <- placebo |>
  mutate(mes_vent = month(desde + 7 * semana + 3), mes_base = month(desde - 15),
         verano_vent = mes_vent %in% c(12, 1, 2), verano_base = mes_base %in% c(12, 1, 2))
placebo_mes |>
  summarise(n = n(), eventos = n_distinct(estacion, desde), rec_med = median(recuperado),
            p25 = quantile(recuperado, .25), p75 = quantile(recuperado, .75),
            desvio_lejos = median(abs(recuperado - 1)), gap_med = median(gap),
            gap_min = min(gap), gap_max = max(gap), .by = mes_vent) |>
  arrange(mes_vent) |>
  print(n = Inf)
# sesgo o dispersión: una celda alta y otra baja es sesgo con signo; las dos
# de verano lejos de 1 para los dos lados es dispersión
placebo_mes |>
  summarise(n = n(), eventos = n_distinct(estacion, desde), rec_med = median(recuperado),
            p25 = quantile(recuperado, .25), p75 = quantile(recuperado, .75),
            desvio_lejos = median(abs(recuperado - 1)), gap_med = median(gap),
            .by = c(verano_base, verano_vent)) |>
  arrange(verano_base, verano_vent)
# las ventanas de verano, evento por evento: ¿todos o dos?
placebo_mes |>
  filter(verano_vent) |>
  summarise(semanas = n(), rec_med = median(recuperado), gap_min = min(gap), gap_max = max(gap),
            mes_base = first(mes_base), .by = c(estacion, desde)) |>
  arrange(desc(rec_med)) |>
  print(n = Inf)

# diciembre solo, evento por evento: ¿lo cargan las comerciales o es general?
# Con el año: amontonados en un diciembre puede ser de ese mes y no del mes
placebo_mes |>
  filter(mes_vent == 12) |>
  summarise(semanas = n(), rec_med = median(recuperado), gap_min = min(gap), gap_max = max(gap),
            anio = paste(unique(year(desde + 7 * semana + 3)), collapse = "+"),
            .by = c(estacion, desde)) |>
  arrange(desc(rec_med))

# test: ¿mes o gap? Si es el mes, dentro del mismo tramo diciembre lee alto y
# el resto cerca de 1
placebo_mes |>
  mutate(dic = mes_vent == 12) |>
  summarise(n = n(), eventos = n_distinct(estacion, desde), rec_med = median(recuperado),
            .by = c(tramo, dic)) |>
  arrange(tramo, dic) |>
  print(n = Inf)

# hasta dónde llega el placebo en cada evento
placebo |> summarise(gap_max = max(gap), .by = c(estacion, desde)) |> arrange(gap_max) |> print(n = Inf)

# Los eventos sin ninguna ventana limpia, con las sucias adentro. Es un
# placebo contaminado: sirve para ver si estos eventos se portan distinto, no
# para validarlos.
sin_placebo <- anti_join(distinct(terminados, estacion, desde), eventos_placebo, by = c("estacion", "desde"))
placebo_sucio <- placebo_con(ventana, limpias = FALSE) |> semi_join(sin_placebo, by = c("estacion", "desde"))
placebo_sucio |>
  summarise(semanas = n(), rec_med = median(recuperado), desvio_lejos = median(abs(recuperado - 1)),
            gap_max = max(gap), .by = c(estacion, desde))
placebo_sucio |>
  summarise(n = n(), eventos = n_distinct(estacion, desde), rec_med = median(recuperado),
            desvio_lejos = median(abs(recuperado - 1)), .by = tramo) |>
  arrange(tramo)

# Largo de la base. Más larga baja el ruido y agranda el gap: se barre.
barrido <- map_dfr(c(14, 28, 56, 84), placebo_con)
barrido |>
  summarise(n = n(), eventos = n_distinct(estacion, desde), rec_med = median(recuperado),
            desvio_lejos = median(abs(recuperado - 1)), .by = c(ventana, tramo)) |>
  arrange(ventana, tramo) |>
  print(n = Inf)

banda <- agregar(placebo, tramo) |> arrange(tramo)
print(banda)


# 1b. El perfil antes del cierre -----------------------------------------
# Si el barrio entero está alto justo antes del cierre, la base de 28 días
# de las vecinas también lo está, y eso explicaría el signo que dan en el
# placebo. Base en las semanas -12 a -9, corregido por el control, para la
# estación y para las vecinas. Bitácora, "Segunda revisión externa".

perfil <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev  <- terminados[k, ]
  pre <- seq(ev$desde - 84, ev$desde - 57, by = "day")
  if (min(pre) < ini_serie) return(tibble())
  map_dfr(1:8, function(w) {
    estimar(ev, pre, seq(ev$desde - 7 * w, ev$desde - 7 * w + 6, by = "day")) |> mutate(semana = -w)
  })
})

perfil |>
  summarise(n = n(), crudo_med = median(crudo), rec_med = median(recuperado),
            vecinas_med = median(vecinas_pct, na.rm = TRUE), .by = semana) |>
  arrange(semana)

perfil |>
  summarise(n = n(), rec_med = median(recuperado), vecinas_med = median(vecinas_pct, na.rm = TRUE),
            .by = c(sucio, semana)) |>
  arrange(sucio, semana) |>
  print(n = Inf)


# 2. Ventana de 60 días --------------------------------------------------

# 2a. Durante el cierre --------------------------------------------------
# Las vecinas tienen que dar el 15% de la etapa 2.
durante <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  estimar(ev, previa(ev), seq(ev$desde, ev$hasta, by = "day"))
})

durante |>
  summarise(n = n(), con_vecinas = sum(!is.na(vecinas_pct)),
            vecinas_med = median(vecinas_pct, na.rm = TRUE),
            absorbe_med = median(absorbe_1000, na.rm = TRUE),
            todas_med = median(absorbe_todas, na.rm = TRUE),
            anillo_med = median(absorbe_anillo, na.rm = TRUE))
agregar(durante, NULL)

# Absorción por banda de distancia, con el control local. Es el perfil del 04
# (acumulado 0,503 a 1000 m y 0,705 a 1500 m, con red) rehecho acá para ver
# si el anillo de 1000 a 1500 absorbe. Banda sin estaciones en el mapa: cero.
# Con estaciones pero ninguna usable: NA. Dos versiones: sacando solo las
# cerradas (la vieja) y con la exclusión del control. Bitácora, "Segunda
# revisión externa".
bandas_dist <- c(0, 400, 700, 1000, 1250, 1500)
# cut() deja afuera los 0 m y vec los cuenta. Hoy el par más cercano está a
# 11 m: si aparece uno a 0, que frene
stopifnot("par de estaciones a 0 m" = all(distancias$metros > 0))

det_durante <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  estimar(ev, previa(ev), seq(ev$desde, ev$hasta, by = "day"), detalle = TRUE)
})

# chequeo: la suma por estación tiene que dar absorbe_1000
det_durante |>
  filter(!excluida, metros <= 1000) |>
  summarise(chk = sum(exceso) / first(esperado), .by = c(estacion, desde)) |>
  inner_join(select(durante, estacion, desde, absorbe_1000), by = c("estacion", "desde")) |>
  summarise(n = n(), max_dif = max(abs(chk - absorbe_1000)))

eventos_det <- distinct(det_durante, estacion, desde, esperado)
grilla <- eventos_det |>
  left_join(select(terminados, estacion, desde, estacion_id), by = c("estacion", "desde")) |>
  cross_join(tibble(banda = cut(bandas_dist[-1], bandas_dist))) |>
  left_join(distancias |>
              filter(metros < 1500) |>
              mutate(banda = cut(metros, bandas_dist)) |>
              distinct(estacion_id, banda) |>
              mutate(hay = TRUE),
            by = c("estacion_id", "banda"))

# balanceado: solo eventos con dato en todas las bandas, para que el
# acumulado no cambie de muestra entre radios
perfil_radio <- function(sacar, balanceado = TRUE) {
  absorcion <- det_durante |>
    filter(!{{ sacar }}) |>
    mutate(banda = cut(metros, bandas_dist)) |>
    summarise(abs_banda = sum(exceso) / first(esperado), .by = c(estacion, desde, banda))
  grilla |>
    left_join(absorcion, by = c("estacion", "desde", "banda")) |>
    mutate(abs_banda = case_when(!is.na(abs_banda) ~ abs_banda, is.na(hay) ~ 0, .default = NA_real_)) |>
    arrange(estacion, desde, banda) |>
    mutate(acum = cumsum(abs_banda), .by = c(estacion, desde)) |>
    filter(!balanceado | all(!is.na(abs_banda)), .by = c(estacion, desde)) |>
    summarise(con_dato = sum(!is.na(abs_banda)), banda_med = median(abs_banda, na.rm = TRUE),
              banda_agr = sum((abs_banda * esperado)[!is.na(abs_banda)]) / sum(esperado[!is.na(abs_banda)]),
              acum_med = median(acum, na.rm = TRUE), con_acum = sum(!is.na(acum)),
              acum_agr = sum((acum * esperado)[!is.na(acum)]) / sum(esperado[!is.na(acum)]),
              .by = banda)
}

perfil_radio(excluida)         # exclusión del control
perfil_radio(excluida, FALSE)  # ídem, todos los eventos con dato en cada banda
perfil_radio(cerrada)          # la vieja: solo las cerradas


# 2a, sigue. ¿La regla de exclusión es correcta? -------------------------
# La regla dice que una estación cerca de un cierre ajeno está absorbiendo. Si
# es cierto, su exceso tiene signo: positivo si el cierre ajeno cae en la
# ventana medida, negativo si cae solo en la base (absorbía en la base y ya
# soltó). Sin las cerradas, que no tienen exceso que medir.

premisa <- function(det) {
  det |>
    filter(excluida, !cerrada) |>
    mutate(tipo = case_when(otro_en_base & otro_en_vent ~ "base y ventana",
                            otro_en_base ~ "solo base",
                            otro_en_vent ~ "solo ventana")) |>
    summarise(estaciones = n(), eventos = n_distinct(estacion, desde),
              exceso_pax = sum(exceso), exceso_pct = sum(exceso) / sum(esperado_est),
              positivas = mean(exceso > 0), .by = tipo) |>
    arrange(tipo)
}

premisa(det_durante)

det_post12 <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  map_dfr(1:2, function(w) {
    vent <- seq(ev$hasta + 7 * (w - 1) + 1, ev$hasta + 7 * w, by = "day")
    estimar(ev, previa(ev), vent, detalle = TRUE) |> mutate(semana = w)
  })
})
premisa(det_post12)

# 2b. Post ---------------------------------------------------------------
# Promedia una recuperación en curso: es un promedio, no un nivel.
post <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev  <- terminados[k, ]
  fin <- min(ev$hasta + largo, fin_serie)
  if (fin - ev$hasta < 20) return(tibble())
  estimar(ev, previa(ev), seq(ev$hasta + 1, fin, by = "day"))
})

post |>
  select(linea, estacion, desde, dias, base, nivel, crudo, recuperado, recuperado_linea,
         recuperado_med, vecinas_pct, n_lejos, peso_max, n_linea, n_vec, n_vec_todas, sucio) |>
  print(n = Inf)

# recuperado_med: el control como mediana de cocientes, sin que lo mande la
# estación más grande de la banda
post |>
  summarise(n = n(), rec_med = median(recuperado), p25 = quantile(recuperado, .25),
            p75 = quantile(recuperado, .75), rec_linea_med = median(recuperado_linea),
            rec_robusto_med = median(recuperado_med), crudo_med = median(crudo))

# los dos controles, evento por evento
cor(post$recuperado, post$recuperado_linea)

post |> summarise(n = n(), rec_med = median(recuperado), .by = sucio)

# en viajes: lo que no se hizo en los dos meses
post |>
  mutate(perdidos = (base * control - nivel) * dias_tramo) |>
  summarise(total = sum(perdidos), por_evento_med = median(perdidos))


# 3. La curva semanal ----------------------------------------------------
# La medida de la etapa 3. Bitácora, "La curva, con bandas".

curva <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  map_dfr(1:semanas, function(w) {
    vent <- seq(ev$hasta + 7 * (w - 1) + 1, ev$hasta + 7 * w, by = "day")
    if (max(vent) > fin_serie) return(tibble())
    estimar(ev, previa(ev), vent) |> mutate(semana = w)
  })
})

curva <- mutate(curva, tramo = tramo_gap(gap))

# gap_min y gap_max: qué tramos del placebo cruza cada semana. El piso, en la
# tabla que sigue
curva |>
  summarise(n = n(), crudo_med = median(crudo), rec_med = median(recuperado),
            rec_linea_med = median(recuperado_linea), rec_robusto_med = median(recuperado_med),
            vecinas_med = median(vecinas_pct, na.rm = TRUE),
            gap_min = min(gap), gap_max = max(gap), .by = semana) |>
  print(n = Inf)

# Piso de cada semana: el placebo del tramo de cada evento-semana. Una semana
# mezcla tramos porque los cierres duran distinto: piso_med es la mediana
# sobre sus eventos. NA en piso_min es un tramo sin placebo.
piso_tramo <- placebo |> summarise(piso = median(recuperado), .by = tramo)
curva |>
  left_join(piso_tramo, by = "tramo") |>
  summarise(n = n(), tramos = n_distinct(tramo), rec_med = median(recuperado),
            piso_med = median(piso, na.rm = TRUE), piso_min = min(piso), piso_max = max(piso),
            .by = semana) |>
  print(n = Inf)

# bootstrap por evento, panel balanceado: los que tienen las 24 semanas
completos  <- curva |> count(estacion, desde) |> filter(n == semanas)
balanceada <- semi_join(curva, completos, by = c("estacion", "desde"))

# test: ¿las semanas de la curva con la ventana en diciembre están más arriba
# que las otras de su misma semana? dif compara unas contra otras; mueve es
# cuánto cambia la mediana publicada sin ellas. Bitácora, "es diciembre".
en_dic <- \(df) mutate(df, dic = month(hasta + 7 * semana - 3) == 12)
en_dic(curva) |>
  filter(dic) |>
  summarise(n = n(), semana_min = min(semana), semana_max = max(semana), .by = c(estacion, desde))
dic_semana <- function(df) en_dic(df) |>
  summarise(n = n(), en_dic = sum(dic), rec_med = median(recuperado),
            dic_med = median(recuperado[dic]), resto_med = median(recuperado[!dic]), .by = semana) |>
  filter(en_dic > 0) |>
  mutate(dif = dic_med - resto_med, mueve = resto_med - rec_med)
dic_curva <- dic_semana(curva)
dic_bal   <- dic_semana(balanceada)
print(dic_curva, n = Inf)
print(dic_bal, n = Inf)
# lo que decide: la mediana de las diferencias sobre las semanas afectadas
bind_rows(curva = dic_curva, balanceada = dic_bal, .id = "serie") |>
  summarise(semanas = n(), dif_med = median(dif), dif_min = min(dif), dif_max = max(dif),
            mueve_max = max(abs(mueve)), .by = serie)

# test: ¿diciembre o eventos rápidos? Residuo de cada evento contra la mediana
# de su semana, en todas sus semanas. Arriba también fuera de diciembre: es el
# evento. En la mediana afuera y arriba adentro: es el mes. Contra las semanas
# vecinas no sirve: en Carlos Gardel y Río serían la parte empinada
en_dic(curva) |>
  mutate(residuo = recuperado - median(recuperado), .by = semana) |>
  filter(any(dic), .by = c(estacion, desde)) |>
  summarise(semanas_dic = sum(dic), res_dic = median(residuo[dic]),
            semanas_resto = sum(!dic), res_resto = median(residuo[!dic]), .by = c(estacion, desde)) |>
  mutate(efecto = res_dic - res_resto)

set.seed(2026)
boot <- map_dfr(1:1000, function(i) {
  completos |>
    select(estacion, desde) |>
    slice_sample(prop = 1, replace = TRUE) |>
    inner_join(balanceada, by = c("estacion", "desde"), relationship = "many-to-many") |>
    summarise(rec_med = median(recuperado), .by = semana) |>
    mutate(rep = i)
})

bandas <- boot |>
  summarise(lo = quantile(rec_med, .05), hi = quantile(rec_med, .95), .by = semana) |>
  left_join(summarise(balanceada, rec_med = median(recuperado), .by = semana), by = "semana")
print(bandas, n = Inf)

# ¿desacelera y vuelve a acelerar, o es ruido? Las diferencias se calculan
# adentro de cada réplica: las tres pendientes salen de los mismos eventos
# remuestreados y están correlacionadas, así que solapar bandas marginales no
# prueba nada.
pendiente <- function(s, v, a, b) {
  k <- between(s, a, b)
  unname(coef(lm(v[k] ~ s[k]))[2])
}
boot |>
  summarise(p_01_08 = pendiente(semana, rec_med, 1, 8),
            p_09_16 = pendiente(semana, rec_med, 9, 16),
            p_17_24 = pendiente(semana, rec_med, 17, 24), .by = rep) |>
  mutate(d_09_menos_01 = p_09_16 - p_01_08,
         d_17_menos_09 = p_17_24 - p_09_16) |>
  pivot_longer(-rep, names_to = "medida", values_to = "p") |>
  summarise(lo = quantile(p, .05), med = median(p), hi = quantile(p, .95),
            positivas = mean(p > 0), .by = medida)

ggplot(bandas, aes(semana)) +
  geom_hline(yintercept = 1, linewidth = 0.3) +
  geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.2) +
  geom_line(data = balanceada, aes(y = recuperado, group = interaction(estacion, desde)),
            alpha = 0.15) +
  geom_line(aes(y = rec_med), linewidth = 0.9) +
  scale_x_continuous(breaks = seq(2, semanas, 2)) +
  coord_cartesian(ylim = c(0.4, 1.4)) +
  labs(x = "semana desde la reapertura", y = "nivel sobre el esperado")


# 4. Las vecinas después de la reapertura --------------------------------
# Con el mismo control que la estación. El 05 las medía contra la red, y la
# deriva de la red las tiraba a cero antes de tiempo. Bitácora, "Las vecinas
# no sueltan en la primera semana".

curva |>
  summarise(n = n(), con_vecinas = sum(!is.na(vecinas_pct)),
            vecinas_med = median(vecinas_pct, na.rm = TRUE),
            p25 = quantile(vecinas_pct, .25, na.rm = TRUE),
            p75 = quantile(vecinas_pct, .75, na.rm = TRUE), .by = semana) |>
  print(n = Inf)

# En entradas de la estación cerrada, contra la banda del placebo del mismo
# tramo de gap. `todas_agr` es la cuenta vieja, con vecinas que absorben de
# otros cierres adentro. Panel balanceado: los eventos con las 24 semanas y
# vecinas y anillo medibles en todas, para que el n no cambie entre semanas.
# Sin cocientes contra el déficit: cuando el déficit está cerca de cero
# explotan.
completos_vec <- curva |>
  filter(!is.na(absorbe_1000), !is.na(absorbe_anillo)) |>
  count(estacion, desde) |>
  filter(n == semanas)

curva |>
  semi_join(completos_vec, by = c("estacion", "desde")) |>
  agregar(semana) |>
  mutate(sin_ubicar = deficit_agr - vecinas_agr - anillo_agr) |>
  print(n = Inf)

# quiénes quedan sin vecinas medibles
curva |> filter(semana == 1, is.na(absorbe_1000)) |> select(estacion, desde, n_vec, n_vec_todas)


# 5. Denominador interanual, con control local ---------------------------
# El mismo período 52 y 104 semanas antes, como en el 05, pero contra el
# control local y no contra la red. Mata también la estacionalidad propia de
# cada estación. weeks() y no years(): conserva el día de la semana.

ventana_interanual <- function(ev) {
  a <- ev$hasta + 1
  b <- min(a + largo - 1, fin_serie)
  if (b - a + 1 < 20) return(NULL)
  # si la propia o una vecina a 1500 m cerró en la ventana de ese año, ese año
  # no sirve
  sucias <- c(ev$estacion_id,
              distancias |> filter(estacion_id == ev$estacion_id, metros <= 1500) |> pull(otra_id))
  anios <- keep(c(52, 104), function(w) {
    pa <- a - weeks(w); pb <- b - weeks(w)
    pa >= ini_serie &&
      nrow(filter(largos_ep, estacion_id %in% sucias, desde <= pb, hasta >= pa)) == 0
  })
  if (length(anios) == 0) return(NULL)
  list(vent = seq(a, b, by = "day"), anios = anios,
       pre = do.call(c, map(anios, \(w) seq(a - weeks(w), b - weeks(w), by = "day"))))
}

interanual <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  v  <- ventana_interanual(ev)
  if (is.null(v)) return(tibble())
  estimar(ev, v$pre, v$vent) |> mutate(anios = paste(v$anios, collapse = "+"))
})

interanual |>
  select(linea, estacion, desde, anios, base, nivel, crudo, recuperado, recuperado_linea,
         n_lejos, n_linea) |>
  print(n = Inf)

# el test: los dos denominadores sobre los mismos eventos. La correlación va
# primero: si va después de una mediana con el mismo nombre, cor() recibe la
# mediana (el r = NA del 05).
comparacion <- post |>
  select(estacion, desde, previo = recuperado) |>
  inner_join(select(interanual, estacion, desde, anios, inter = recuperado),
             by = c("estacion", "desde"))

comparacion |> mutate(dif = inter - previo) |> arrange(dif) |> print(n = Inf)
comparacion |>
  summarise(r = cor(previo, inter), n = n(), previo_med = median(previo),
            inter_med = median(inter), dif_med = median(inter - previo))


# 6. Largo del cierre ----------------------------------------------------
# Test del hábito: si los cierres largos vuelven más abajo, el hábito se muda.
# Correlación de rango en vez de cuatro grupos de cinco.

post |> summarise(rho = cor(dias, recuperado, method = "spearman"),
                  rho_linea = cor(dias, recuperado_linea, method = "spearman"), n = n())

curva |>
  filter(semana %in% c(4, 8, 12, 16)) |>
  summarise(rho = cor(dias, recuperado, method = "spearman"), n = n(), .by = semana)


# Anexo. Por qué se fue f ------------------------------------------------
# El f del 05 es total de red sobre días. Entre el 2024-01-08 y el 2024-03-06
# la D no tiene filas en presencia, y cualquier ventana que cruce ese tramo
# divide por una red sin la D. Acá, el mismo cociente con media por estación.
# Bitácora, "El hueco de la D".

f_red <- function(linea_ev, pre, vent) {
  t <- serie |>
    filter(fecha %in% c(pre, vent), linea != linea_ev) |>
    mutate(tramo = if_else(fecha %in% pre, "pre", "x"))
  total <- summarise(t, pax = sum(pax) / n_distinct(fecha), .by = tramo)
  por_estacion <- t |>
    summarise(pax = mean(pax), .by = c(estacion_id, tramo)) |>
    pivot_wider(names_from = tramo, values_from = pax) |>
    filter(!is.na(pre), !is.na(x))
  tibble(f_05 = total$pax[total$tramo == "x"] / total$pax[total$tramo == "pre"],
         f_por_estacion = sum(por_estacion$x) / sum(por_estacion$pre))
}

sin_d <- seq(as.Date("2024-01-08"), as.Date("2024-03-06"), by = "day")

# interanual del 05
map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  v  <- ventana_interanual(ev)
  if (is.null(v)) return(tibble())
  f_red(ev$linea, v$pre, v$vent) |>
    mutate(estacion = ev$estacion, linea = ev$linea, dias_sin_d = sum(v$pre %in% sin_d),
           .before = 1)
}) |>
  filter(dias_sin_d > 0)

# curva de Jujuy, semanas 12 a 24
jujuy <- filter(terminados, estacion == "JUJUY")
map_dfr(12:24, function(w) {
  vent <- seq(jujuy$hasta + 7 * (w - 1) + 1, jujuy$hasta + 7 * w, by = "day")
  f_red(jujuy$linea, previa(jujuy), vent) |> mutate(semana = w, dias_sin_d = sum(vent %in% sin_d), .before = 1)
})
