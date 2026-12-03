library(tidyverse)
library(sf)
options(scipen = 999)
panel     <- read_csv("data/processed/molinetes_diario.csv")
dias_ok   <- read_csv("data/processed/dias_ok.csv")
presencia <- read_csv("data/processed/presencia.csv")
episodios <- read_csv("data/processed/episodios.csv")
cierres   <- read_csv("data/manual/cierres.csv")

detectados <- filter(episodios, dias >= 7)

serie <- presencia |>
  filter(presente) |>
  select(linea, estacion, estacion_id, fecha, pax)


# Distancias -------------------------------------------------------------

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
  filter(estacion_id != otra_id) |> # saco la diagonal de la matriz. 
  left_join(rename(ids, estacion_id = id, linea = linea), by = "estacion_id") |>
  left_join(select(ids, otra_id = id, otra_linea = linea, otra = estacion), by = "otra_id") |>
  mutate(misma_linea = linea == otra_linea)

# Cuánto mide el salto entre estaciones contiguas. Si el máximo pasa de 1500,
# cualquier radio fijo deja estaciones sin vecina.
distancias |> filter(misma_linea) |> slice_min(metros, n = 1, by = estacion_id) |>
  pull(metros) |> summary()


# Efecto por cierre ------------------------------------------------------

eventos <- filter(episodios, dias >= 7)
ventana <- 28 #dias previos para la medicion

efecto <- map_dfr(seq_len(nrow(eventos)), function(k) {
  ev  <- eventos[k, ]
  pre <- seq(ev$desde - ventana, ev$desde - 1, by = "day")
  dur <- seq(ev$desde, ev$hasta, by = "day")

  d <- serie |>
    filter(fecha %in% c(pre, dur)) |>
    mutate(tramo = if_else(fecha %in% pre, "pre", "dur")) |>
    summarise(pax = sum(pax) / n_distinct(fecha), .by = c(estacion_id, tramo)) |>
    pivot_wider(names_from = tramo, values_from = pax)

  base <- d$pre[d$estacion_id == ev$estacion_id]
  if (length(base) == 0 || is.na(base)) return(tibble())

  # el resto de la red como contrafáctico de tendencia
  t <- serie |>
    filter(fecha %in% c(pre, dur), linea != ev$linea) |>
    mutate(tramo = if_else(fecha %in% pre, "pre", "dur")) |>
    summarise(pax = sum(pax) / n_distinct(fecha), .by = tramo)
  f <- t$pax[t$tramo == "dur"] / t$pax[t$tramo == "pre"]

  distancias |>
    filter(estacion_id == ev$estacion_id, metros < 3000) |>
    inner_join(d, by = c("otra_id" = "estacion_id")) |>
    filter(!is.na(pre), !is.na(dur)) |>
    transmute(linea, estacion = ev$estacion, estacion_id, desde = ev$desde,
              dias = ev$dias, base, tendencia = f,
              otra, otra_id, otra_linea, misma_linea, metros,
              pre, dur, esperado = pre * f, exceso = dur - pre * f)
})


# Hasta dónde llega la absorción -----------------------------------------

bandas <- efecto |>
  mutate(banda = cut(metros, c(0, 400, 700, 1000, 1500, 2000, 3000))) |>
  summarise(exceso = sum(exceso), base = first(base),
            .by = c(estacion, desde, banda)) |>
  mutate(absorbido = exceso / base)

bandas |>
  summarise(n = n(), mediana = median(absorbido),
            p25 = quantile(absorbido, .25), p75 = quantile(absorbido, .75),
            .by = banda) |>
  arrange(banda)

ggplot(bandas, aes(banda, absorbido * 100)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_boxplot(outlier.size = 0.6) +
  labs(x = "distancia a la estación cerrada (m)",
       y = "pasajeros recuperados cada 100 de la cerrada")


# El número del titular --------------------------------------------------

inmediatas <- efecto |>
  filter(misma_linea) |>
  slice_min(metros, n = 2, by = c(estacion, desde))

resumen <- inmediatas |>
  summarise(base = first(base), dias = first(dias), tendencia = first(tendencia),
            vecinas = n(), exceso = sum(exceso),
            .by = c(linea, estacion, desde)) |>
  mutate(absorbido = exceso / base) |>
  arrange(desde)

print(resumen, n = Inf)

resumen |> summarise(n = n(), mediana = median(absorbido),
                     p25 = quantile(absorbido, .25), p75 = quantile(absorbido, .75))


acumulado <- map_dfr(c(400, 700, 1000, 1500, 2000, 3000), function(r) {
  efecto |>
    filter(metros <= r) |>
    summarise(exceso = sum(exceso), base = first(base), .by = c(linea, estacion, desde)) |>
    mutate(absorbido = exceso / base, radio = r)
})

acumulado |>
  summarise(n = n(), mediana = median(absorbido),
            p25 = quantile(absorbido, .25), p75 = quantile(absorbido, .75),
            .by = radio)

ggplot(acumulado, aes(radio, absorbido * 100, group = radio)) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_boxplot(outlier.size = 0.6) +
  labs(x = "radio (m)", y = "pasajeros recuperados cada 100 de la cerrada")


# 1. Compensación por estacionalidad por estación -------------------------------

estacional <- serie |>
  mutate(anio = year(fecha), mes = month(fecha)) |>
  summarise(pax = mean(pax), .by = c(estacion_id, anio, mes)) |>
  mutate(nivel = median(pax), .by = c(estacion_id, anio)) |>
  summarise(indice = median(pax / nivel), anios = n_distinct(anio),
            .by = c(estacion_id, mes))

estacional |>
  left_join(ids, by = c("estacion_id" = "id")) |>
  ggplot(aes(mes, indice, group = estacion_id)) +
  geom_line(alpha = 0.15) +
  geom_line(data = ~ filter(.x, estacion %in% c("LIMA", "SAN PEDRITO", "RETIRO")),
            aes(colour = estacion), linewidth = 0.8) +
  scale_x_continuous(breaks = 1:12) +
  labs(x = NULL, y = "índice estacional", colour = NULL)

# Confiabilidad partiendo los años en dos mitades: mediana 0,69, un cuarto
# por debajo de 0,42, algunas negativas. Con una forma común tan marcada,
# dos mitades de ruido ya deberían dar 0,90. El índice por estación no sirve.
mitades <- serie |>
  mutate(anio = year(fecha), mes = month(fecha),
         grupo = if_else(anio %% 2 == 0, "par", "impar")) |>
  summarise(pax = mean(pax), .by = c(estacion_id, grupo, anio, mes)) |>
  mutate(nivel = median(pax), .by = c(estacion_id, anio)) |>
  summarise(indice = median(pax / nivel), .by = c(estacion_id, grupo, mes)) |>
  pivot_wider(names_from = grupo, values_from = indice)

mitades |> summarise(r = cor(par, impar, use = "complete.obs"), .by = estacion_id) |>
  pull(r) |> summary()

# Las extremas son Facultad de Derecho y Facultad de
# Medicina en enero. Estacionalidad propia, dinámica diferente. 
estacional |> filter(indice < 0.7) |>
  left_join(ids, by = c("estacion_id" = "id")) |> arrange(indice)

# Pero toca un solo evento, y de forma leve: Palermo, con Ministro Carranza
# en 0,666. Y el sesgo va hacia abajo, así que ese 0,33 es un piso.
inmediatas |>
  distinct(estacion, desde, dias, otra, otra_id) |>
  mutate(mes = map2(desde, desde + dias, ~ unique(month(seq(.x, .y, by = "day"))))) |>
  unnest(mes) |>
  left_join(estacional, by = c("otra_id" = "estacion_id", "mes")) |>
  summarise(indice_min = min(indice), .by = c(estacion, desde, otra)) |>
  filter(indice_min < 0.7)


# 2. ¿Hay una baja general? ----------------------------------------------

# Panel balanceado, saco las que me faltan meses cuando una
# línea está excluida por dias_ok. Y mediana del total diario, no promedio:
# con promedio, junio 2024 daba 456k porque tuvo cinco domingos y un feriado.
balanceadas <- serie |>
  mutate(mes = month(fecha)) |>
  distinct(estacion_id, anio = year(fecha), mes) |>
  count(estacion_id, mes) |>
  filter(n == 4)

serie |>
  mutate(anio = year(fecha), mes = month(fecha)) |>
  semi_join(balanceadas, by = c("estacion_id", "mes")) |>
  summarise(pax = sum(pax), .by = c(anio, mes, fecha)) |>
  summarise(pax = median(pax), .by = c(anio, mes)) |>
  pivot_wider(names_from = anio, values_from = pax) |>
  arrange(mes)

# Salto de 15 a 20% entre 2023 y 2024, y después plano.
# Factores exógenos? Cortes abruptos por subas de tarifa? 
# En 2024 subió fuerte: de $125 en Febrero a $832 en Diciembre 2024
# https://observatoriociudad.org/informe-sobre-la-evoluci%C3%B3n-de-pasajeros-y-la-tarifa-del-subte-de-la-ciudad-de-buenos-aires-en-la-%C3%BAltima-d%C3%A9cada-2015-2025/

# 3. ¿La estacionalidad difiere entre líneas? ----------------------------

estacional_linea <- serie |>
  mutate(anio = year(fecha), mes = month(fecha)) |>
  summarise(pax = sum(pax), .by = c(linea, anio, mes, fecha)) |>
  summarise(pax = median(pax), .by = c(linea, anio, mes)) |>
  mutate(nivel = median(pax), .by = c(linea, anio)) |>
  summarise(indice = median(pax / nivel), .by = c(linea, mes))

# De marzo a noviembre las seis caen dentro de 3 o 4 puntos. El spread se
# concentra en enero, julio y diciembre, y en enero llega al 32%.
estacional_linea |> pivot_wider(names_from = linea, values_from = indice) |> arrange(mes)


# 4. ¿Es confiable ese índice? -------------------------------------------

serie |>
  mutate(anio = year(fecha), mes = month(fecha)) |>
  summarise(pax = sum(pax), .by = c(linea, anio, mes, fecha)) |>
  summarise(pax = median(pax), .by = c(linea, anio, mes)) |>
  mutate(indice = pax / median(pax), .by = c(linea, anio)) |>
  filter(mes %in% c(1, 7, 12)) |>
  pivot_wider(names_from = anio, values_from = indice, id_cols = c(linea, mes)) |>
  arrange(mes, linea) |> print(n = 18)

# Julio en la E: 0,800 / 0,844 / 0,820 / 0,799. Soporta.
# Enero 2024  da 0,89 a 1,00 en las seis líneas contra 0,42-0,60 en
# 2023 y 0,56-0,81 en 2025 y 2026. Es el quiebre de nivel tarifario dentro del
# año: enero quedó al nivel viejo y el denominador anual es el nuevo. La
# mediana entre cuatro años lo descarta, pero por suerte: las dos anomalías
# cayeron para lados opuestos.


# 5. ¿Cuánto sesga a cada evento? ----------------------------------------
#  Comparando el ratio estacional de la línea del cierre contra el de las otras

idx_dia <- tibble(fecha = seq(min(serie$fecha), max(serie$fecha), by = "day")) |>
  mutate(mes = month(fecha)) |>
  left_join(estacional_linea, by = "mes", relationship = "many-to-many")

sesgo <- map_dfr(seq_len(nrow(eventos)), function(k) {
  ev  <- eventos[k, ]
  pre <- seq(ev$desde - ventana, ev$desde - 1, by = "day")
  dur <- seq(ev$desde, ev$hasta, by = "day")

  x <- idx_dia |>
    filter(fecha %in% c(pre, dur)) |>
    mutate(tramo = if_else(fecha %in% pre, "pre", "dur")) |>
    summarise(indice = mean(indice), .by = c(linea, tramo)) |>
    pivot_wider(names_from = tramo, values_from = indice) |>
    mutate(ratio = dur / pre)

  tibble(linea = ev$linea, estacion = ev$estacion, desde = ev$desde,
         propia = x$ratio[x$linea == ev$linea],
         otras  = mean(x$ratio[x$linea != ev$linea]))
}) |>
  mutate(sesgo = propia / otras) |>
  arrange(sesgo)

print(sesgo, n = Inf)

# La mayoría dan dentro de una ventana baja.

# 6. Apalancamiento ------------------------------------------------------

# Cierres chicos pegados a vecinas grandes dan estimaciones inestables?
inmediatas |>
  summarise(base = first(base), vecinas = sum(pre), .by = c(estacion, desde)) |>
  mutate(apalancamiento = vecinas / base) |>
  arrange(desc(apalancamiento))