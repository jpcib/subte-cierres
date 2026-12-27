library(tidyverse)

list.files("data/processed/")

read_csv("data/processed/molinetes_diario.csv") |> 
  glimpse()

read_csv("data/processed/episodios.csv") |> 
  glimpse()


dl <- read_csv("data/processed/dias_linea.csv") |> 
  filter(ratio > 0.05) |> 
  group_by(anio = year(fecha),mes = month(fecha)) |> 
  summarise(pax = sum(pax)) |> 
  ungroup() 

dl |> 
  # group_by(anio) |> 
  # summarise(pax = sum(pax)) |> 
  group_by(anio) |> 
  summarise(mean(pax))

# Días habiles de enero a septiembre para el chequeo de tendencia de ridership

read_csv("data/processed/dias_linea.csv") |>  
  filter(ratio > 0.05, wday(fecha, week_start = 1) <= 5, month(fecha) <= 9) |>
  summarise(pax = sum(pax), pagos = sum(pagos), lineas = n(), .by = fecha) |>
  filter(lineas == max(lineas)) |>
  mutate(anio = year(fecha)) |>
  summarise(dias = n(), pax = median(pax), pagos = median(pagos), .by = anio) |>
  arrange(anio) |>
  mutate(pax_vs_anterior = pax / lag(pax) - 1,
         pagos_vs_anterior = pagos / lag(pagos) - 1) |> 
    mutate(pax_vs_2023 = pax / pax[anio == 2023] - 1,
         pagos_vs_2023 = pagos / pagos[anio == 2023] - 1)



ep <- read_csv("data/processed/episodios.csv") |> 
  glimpse()

ep |> 
  filter(dias >= 7)


source("R/setup.R")

# 24 cierres, incluidos los 5 abiertos. Medicina se cae sola
diario <- map_dfr(seq_len(nrow(largos_ep)), \(k) {
  ev <- largos_ep[k, ]
  estimar(ev, previa(ev), seq(ev$desde, ev$hasta, by = "day"))
}) |>
  mutate(esperado = base * control)

diario |> 
  select(linea, estacion, desde, hasta, base, control, esperado) |>
  #summarise(sum(esperado))
  arrange(desc(esperado)) |> print(n = Inf)

# Por fecha: suma de las que estaban cerradas ese día
por_dia <- diario |>
  mutate(fecha = map2(desde, hasta, \(a, b) seq(a, b, by = "day"))) |>
  unnest(fecha) |>
  summarise(cerradas = n(), esperado = sum(esperado), .by = fecha)
por_dia |> slice_max(esperado, n = 1) #cantidad de pasajes. 

# Facultad de Medicina: base en las mismas semanas de 2023
med  <- filter(largos_ep, estacion == "FACULTAD DE MEDICINA")
vent <- seq(med$desde, med$hasta, by = "day")
estimar(med, vent - 364, vent) |> transmute(estacion, base, control, esperado = base * control)

# Línea D entera: 28 días previos, control = resto de la red
d_ids <- serie |> filter(linea == "D") |> distinct(estacion_id) |> pull()
md <- medias(seq(as.Date("2023-12-11"), as.Date("2024-01-07"), by = "day"),
             seq(as.Date("2024-01-08"), as.Date("2024-03-06"), by = "day")) |>
  mutate(es_d = estacion_id %in% d_ids)
resto <- filter(md, !es_d, !is.na(pre), !is.na(x))
tibble(base = sum(md$pre[md$es_d], na.rm = TRUE),
       control = sum(resto$x) / sum(resto$pre)) |>
  mutate(esperado = base * control)

es_finde <- \(f) wday(f, week_start = 1) >= 6

diario_tipo <- map_dfr(c("habil", "finde"), \(tipo) {
  solo <- \(f) f[es_finde(f) == (tipo == "finde")]
  map_dfr(seq_len(nrow(largos_ep)), \(k) {
    ev <- largos_ep[k, ]
    estimar(ev, solo(previa(ev)), solo(seq(ev$desde, ev$hasta, by = "day")))
  }) |>
    mutate(tipo = tipo, esperado = base * control)
})

diario_tipo |> summarise(n = n(), personas = sum(esperado), .by = tipo)

# por estación, para ver dónde cambia más
diario_tipo |>
  select(linea, estacion, desde, tipo, esperado) |>
  pivot_wider(names_from = tipo, values_from = esperado) |>
  mutate(finde_sobre_habil = finde / habil) |>
  arrange(desc(habil)) |> print(n = Inf)


library(tidyverse)

cerradas <- read_csv("data/processed/episodios.csv") |>
  filter(dias >= 7)                                  # 25
  # |> filter(estacion != "FACULTAD DE MEDICINA")    # 24

por_estacion <- read_csv("data/processed/presencia.csv") |>
  filter(presente) |>
  mutate(tipo = if_else(wday(fecha, week_start = 1) >= 6, "finde", "habil"),
         cerro = estacion_id %in% cerradas$estacion_id) |>
  summarise(todos = mean(pax),
            habil = mean(pax[tipo == "habil"]),
            finde = mean(pax[tipo == "finde"]),
            .by = c(linea, estacion, estacion_id, cerro))

# total de las que cerraron, de la red, y qué parte es
por_estacion |>
  pivot_longer(c(todos, habil, finde), names_to = "tipo", values_to = "pax") |>
  summarise(estaciones = sum(cerro),
            cerradas = sum(pax[cerro]),
            red = sum(pax),
            pct = cerradas / red,
            .by = tipo)

# estación por estación
por_estacion |> filter(cerro) |> arrange(desc(habil)) |> print(n = Inf)


# test: el agregado de absorción sin pedir anillo medible. agregar() saca a
# Palermo solo por el anillo; acá entran los 18 con vecinas
durante <- map_dfr(seq_len(nrow(terminados)), \(k) {
  ev <- terminados[k, ]
  estimar(ev, previa(ev), seq(ev$desde, ev$hasta, by = "day"))
})
stopifnot(nrow(durante) == 19)

durante |>
  filter(!is.na(absorbe_1000)) |>
  mutate(esperado = base * control) |>
  summarise(n = n(),
            vecinas_agr = sum(absorbe_1000 * esperado) / sum(esperado),
            todas_agr   = sum(absorbe_todas * esperado) / sum(esperado))


# test: General San Martín, vecina por vecina. Si el −11% es Retiro, Retiro
# carga casi todo el exceso negativo y las demás quedan cerca de 0
gsm <- filter(terminados, estacion == "GENERAL SAN MARTIN")
estimar(gsm, previa(gsm), seq(gsm$desde, gsm$hasta, by = "day"), detalle = TRUE) |>
  filter(metros <= 1000, !excluida) |>
  left_join(select(ids, estacion_id = id, vecina = estacion, linea), by = "estacion_id") |>
  mutate(pct = exceso / esperado_est) |>
  select(vecina, linea, metros, esperado_est, exceso, pct) |>
  arrange(exceso)

# y cuándo empieza: semana a semana, cada vecina sobre su base y sobre el control
sem <- seq(gsm$desde - 56, gsm$hasta + 28, by = "week")
map_dfr(sem, \(s) {
  m <- medias(previa(gsm), seq(s, s + 6, by = "day"))
  d <- filter(distancias, estacion_id == gsm$estacion_id)
  ctl <- m |> filter(estacion_id %in% d$otra_id[between(d$metros, 1500, 3000)], !is.na(x), !is.na(pre))
  m |>
    filter(estacion_id %in% d$otra_id[d$metros <= 1000]) |>
    mutate(semana = s, q = (x / pre) / (sum(ctl$x) / sum(ctl$pre)))
}) |>
  left_join(select(ids, estacion_id = id, vecina = estacion, linea), by = "estacion_id") |>
  select(semana, vecina, linea, q) |>
  pivot_wider(names_from = c(vecina, linea), values_from = q) |>
  print(n = Inf)


# test: si es temporada de Retiro y no el cierre, en 2022 (sin cierre) las
# mismas vecinas dan alto en enero y bajo de marzo a junio contra base febrero
gsm_22 <- mutate(gsm, desde = desde - 364, hasta = hasta - 364)
sem_22 <- seq(gsm_22$desde - 56, gsm_22$hasta + 28, by = "week")
map_dfr(sem_22, \(s) {
  m <- medias(previa(gsm_22), seq(s, s + 6, by = "day"))
  d <- filter(distancias, estacion_id == gsm$estacion_id)
  ctl <- m |> filter(estacion_id %in% d$otra_id[between(d$metros, 1500, 3000)], !is.na(x), !is.na(pre))
  m |>
    filter(estacion_id %in% d$otra_id[d$metros <= 1000]) |>
    mutate(semana = s, q = (x / pre) / (sum(ctl$x) / sum(ctl$pre)))
}) |>
  left_join(select(ids, estacion_id = id, vecina = estacion, linea), by = "estacion_id") |>
  select(semana, vecina, linea, q) |>
  pivot_wider(names_from = c(vecina, linea), values_from = q) |>
  print(n = Inf)

