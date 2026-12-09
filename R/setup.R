# Setup común de las etapas 2 y 3. Lo usan scripts/04-absorcion-v2.R,
# scripts/05-reapertura-v2.R, el chequeo de semanas 1 y 2 y el test.
#
# Vive acá y no copiado en cada script porque son cuatro llamadores y porque
# una copia desincronizada no falla: cambia los números. `ventana <- 28` en
# dos archivos es el caso que más duele.
#
# Carga datos, arma distancias y la matriz estación × día, y trae el
# estimador. Los parámetros propios de cada etapa quedan en su script.
# Las rutas son relativas: correr desde la raíz del proyecto.

library(tidyverse)
library(sf)
options(scipen = 999)
options(width = 200, tibble.width = Inf)  # el log de salidas/ es la referencia: ancho fijo
presencia <- read_csv("data/processed/presencia.csv")
episodios <- read_csv("data/processed/episodios.csv")

serie <- presencia |>
  filter(presente) |>
  select(linea, estacion, estacion_id, fecha, pax)

ini_serie <- min(serie$fecha)
fin_serie <- max(serie$fecha)


# Estaciones, distancias y eventos ---------------------------------------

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

# Ventanas. `ventana` la usan las dos etapas y el estimador. `largo` es de la
# etapa 3, pero va acá igual: el test fija valores de esa ventana, y una copia
# desincronizada lo haría pasar contra otra sin avisar.
ventana <- 28  # días previos al cierre
largo   <- 60  # ventana post de la etapa 3. Sin rampa: bitácora, 2026-12-08


# La matriz ---------------------------------------------------------------

# Matriz estación × día, NA donde la estación no midió. Las medias por tramo
# salen de acá y no de filtrar la serie: el barrido del placebo son miles de
# llamadas.
stopifnot(anyDuplicated(select(serie, estacion_id, fecha)) == 0)
fechas_panel <- seq(ini_serie, fin_serie, by = "day")
est_panel    <- sort(unique(serie$estacion_id))
mat <- matrix(NA_real_, length(est_panel), length(fechas_panel),
              dimnames = list(est_panel, as.character(fechas_panel)))
mat[cbind(as.character(serie$estacion_id), as.character(serie$fecha))] <- serie$pax

# Las funciones del estimador están en R/estimador.R. Esperan los objetos de
# acá arriba, y `estimador_requiere()` frena temprano si falta alguno.
source("R/estimador.R")
estimador_requiere()
