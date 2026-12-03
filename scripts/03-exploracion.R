
library(tidyverse)


# Insumos limpios ---------------------------------------------------------------
panel <- read_csv("data/processed/molinetes_diario.csv")
molinete_dia <- read_csv("data/processed/molinete_dia.csv")
fechas <- read_csv(, "notas/fechas.csv")

glimpse(panel)
glimpse(molinete_dia)
glimpse(fechas)

# Exploración ---------------------------------------------------------------
estaciones_x_linea <- panel |>
  distinct(linea, estacion) |>
  count(linea, name = "estaciones")
estaciones_x_linea

panel_x_archivo |>
  filter(str_detect(estacion, "INDEPENDENCIA")) |>
  group_by(linea, estacion) |>
  summarise(dias = n(), pax = sum(pax),
            desde = min(fecha), hasta = max(fecha), .groups = "drop")

dias_linea <- panel |>
  group_by(linea, fecha) |>
  summarise(estaciones = n(), .groups = "drop")

dias_linea |> group_by(linea) |> summarise(tipico = median(estaciones))

dias_linea |>
  group_by(linea) |>
  filter(estaciones < median(estaciones)) |>
  arrange(linea, fecha) |>
  print(n = 50)

dias_linea |>
  mutate(dia = wday(fecha)) |>
  group_by(linea, dia) |>
  summarise(mediana = median(estaciones), .groups = "drop") |>
  pivot_wider(names_from = dia, values_from = mediana)
  

# Validación externa contra el dataset oficial de estaciones ------------------
# Tablas de alias generado por claude

alias <- read_csv("data/estaciones_alias.csv")
alias

panel |> 
  distinct(linea, estacion) |> 
  filter(linea == "E")

anti_join(distinct(panel, linea, estacion), alias, by = c("linea", "estacion"))

oficial <- sf::st_read("data/estaciones-de-subte.geojson", quiet = TRUE) |>
  sf::st_drop_geometry() |> janitor::clean_names()

anti_join(oficial, alias, by = c("id" = "id_oficial"))