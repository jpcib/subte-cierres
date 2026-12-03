
library(tidyverse)


# Insumos limpios ---------------------------------------------------------------
panel <- read_csv("data/processed/molinetes_diario.csv")
molinete_dia <- read_csv("data/processed/molinete_dia.csv")
fechas <- read_csv( "notas/fechas.csv")

glimpse(panel)
glimpse(molinete_dia)
glimpse(fechas)

# Exploración ---------------------------------------------------------------
estaciones_x_linea <- panel |>
  distinct(linea, estacion) |>
  count(linea, name = "estaciones")
estaciones_x_linea

# panel_x_archivo |>
#   filter(str_detect(estacion, "INDEPENDENCIA")) |>
#   group_by(linea, estacion) |>
#   summarise(dias = n(), pax = sum(pax),
#             desde = min(fecha), hasta = max(fecha), .groups = "drop")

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
# Tablas de alias generado por claude en base al geojson y panel.

alias <- read_csv("data/manual/estaciones_alias.csv")
alias

oficial <- sf::st_read("data/estaciones-de-subte.geojson", quiet = TRUE) |>
  sf::st_drop_geometry() |> janitor::clean_names()

# Si da 0 es que no quedaron estaciones del panel sin match
anti_join(distinct(panel, linea, estacion), alias, by = c("linea", "estacion"))

#si da cero es que todas las del oficial matchean
anti_join(oficial, alias, by = c("id" = "id_oficial"))

# Agrego id_estacion al panel. 
panel <- panel |> 
  left_join(alias |> 
              select(estacion_id = id_oficial, linea, estacion), 
            by = c("linea", "estacion")) |> 
  relocate(estacion_id, .after = estacion)

# panel_id |> 
#   distinct(estacion_id,linea,estacion) |> 
#   print(n = Inf)

# Detectar huecos en la serie de tiempo.
# Algunas precisiones: 
# - una semana o más dias seguidos sin ticket por estacion. 
# para que el efecto de la cantidad de pasajeros luego pueda ser estabilizado
# - Dias en que la red entera no funcionó? 

panel |> 
  glimpse()

dias_ok <- panel |>
  count(linea, fecha, name = "estaciones") |>
  group_by(linea) |>
  filter(estaciones >= max(estaciones)) |>   # o el padrón oficial como referencia
  ungroup() |>
  select(linea, fecha)
# Problema aca, la linea estuvo de paro completa, pero la detecta como dos dias de menos estaciones porque hay algunos pax. 
# Deben ser ingresos del personal
lubridate::duration(min(panel$fecha), max(panel$fecha))
# 6257 días de operacion de 8195 

presencia <- panel |>
  distinct(linea, estacion) |>
  left_join(dias_ok, by = "linea", relationship = "many-to-many") |>
  left_join(mutate(panel, presente = TRUE) |> select(linea, estacion, fecha, presente),
            by = c("linea", "estacion", "fecha")) |>
  mutate(presente = coalesce(presente, FALSE)) |>
  arrange(linea, estacion, fecha)

panel |> 
  filter(linea == "E") |> 
  filter(fecha == date("2023-11-19")) 

dias_linea <- panel |>
  summarise(estaciones = n(),
            pax    = sum(pax),
            pagos  = sum(pax_pagos),
            franq  = sum(pax_franq),
            .by = c(linea, fecha)) |>
  mutate(pct_pagos = pagos / pmax(pax, 1)) |> 
  glimpse()
dias_linea |> 
  #group_by(linea,fecha) |> 
  filter(pct_pagos <= mean(pct_pagos)) |> view()

red_dia <- panel |>
  summarise(pax = sum(pax), estaciones = n(), lineas = n_distinct(linea),
            .by = fecha) |>
  arrange(fecha)

red_dia |> slice_min(pax, n = 50) |> arrange(pax) |> print(n = 50)

red_dia |>
  arrange(pax) |>
  mutate(orden = row_number(),
         dia = lubridate::wday(fecha, label = TRUE, week_start = 1)) |>
  ggplot(aes(orden, pax, colour = dia)) +
  geom_point(size = 0.8) +
  scale_y_log10(labels = scales::label_number(big.mark = ".")) +
  labs(x = "días ordenados por volumen", y = "pasajeros en la red (log)",
       colour = NULL)

dias_linea <- panel |>
  summarise(pax = sum(pax), estaciones = n(), .by = c(linea, fecha)) |>
  mutate(normal = median(pax), .by = linea) |>
  mutate(ratio = pax / normal)
dias_linea |>
  group_by(linea) |>
  arrange(ratio, .by_group = TRUE) |>
  mutate(orden = row_number()) |>
  ungroup() |>
  filter(orden <= 100) |>
  ggplot(aes(orden, ratio)) +
  geom_point(size = 0.8) +
  geom_hline(yintercept = 0.05, linetype = "dashed") +
  scale_y_log10() +
  facet_wrap(~ linea) +
  labs(x = "días ordenados por ratio", y = "pax / mediana de la línea (log)")

dias_linea |> summarise(bajos = sum(ratio < 0.05), .by = linea)

dias_linea |> filter(linea == "D", ratio < 0.05) |>
  arrange(fecha) |> select(fecha, pax, ratio, estaciones) |> 
  print(n = Inf)


dias_linea |>
  filter(fecha %in% as.Date(c("2023-10-22", "2023-11-19", "2025-04-10", "2026-02-19"))) |>
  select(linea, fecha, pax, ratio, estaciones) |> arrange(fecha, linea)

dias_linea |> filter(linea == "D", between(fecha, as.Date("2024-03-01"), as.Date("2024-04-15"))) |>
  select(fecha, pax, ratio, estaciones) |> print(n = Inf)

panel |> 
  filter(linea == "D", between(fecha, as.Date("2024-03-01"), as.Date("2024-04-15"))) |>
  select(fecha, pax, pax_pagos, estacion) |> 
  print(n = Inf)
