
library(tidyverse)
options(scipen = 999)


# Insumos limpios ---------------------------------------------------------------
panel <- read_csv("data/processed/molinetes_diario.csv")
molinete_dia <- read_csv("data/processed/molinete_dia.csv")
fechas <- read_csv("scripts/salidas/fechas.csv")
# cierres <- read_csv("data/manual/cierres.csv")
alias <- read_csv("data/manual/estaciones_alias.csv")

oficial <- sf::st_read("data/estaciones-de-subte.geojson", quiet = TRUE) |>
  sf::st_drop_geometry() |>
  janitor::clean_names()

# Chequeo de nombres y estaciones ----------------------------------------------
# Los dos tienen que dar 0: el primero son estaciones del panel sin alias,
# el segundo son estaciones del padrón oficial que no mapeé.
anti_join(distinct(panel, linea, estacion), alias, by = c("linea", "estacion"))
anti_join(oficial, alias, by = c("id" = "id_oficial"))

panel <- panel |>
  left_join(select(alias, estacion_id = id_oficial, linea, estacion),
            by = c("linea", "estacion")) |>
  relocate(estacion_id, .after = estacion)


# Exploración ---------------------------------------------------------------


estaciones_x_linea <- panel |>
  distinct(linea, estacion) |>
  count(linea, name = "estaciones")
estaciones_x_linea

# OLD ####
# dias_linea <- panel |>
#   group_by(linea, fecha) |>
#   summarise(estaciones = n(), .groups = "drop")

# dias_linea |> group_by(linea) |> summarise(tipico = median(estaciones))

# dias_linea |>
#   group_by(linea) |>
#   filter(estaciones < median(estaciones)) |>
#   arrange(linea, fecha) |>
#   print(n = 50)

# dias_linea |>
#   mutate(dia = wday(fecha)) |>
#   group_by(linea, dia) |>
#   summarise(mediana = median(estaciones), .groups = "drop") |>
#   pivot_wider(names_from = dia, values_from = mediana)
  
# TEST 2 ####
# Primero probé con la cantidad de estaciones que reporta cada línea, pero no
# sirve: el 25 y 26 de marzo de 2023 la A estuvo de paro entera y aparecen
# igual varias estaciones con poquisimos pasajeros, todos franquiciados, que
# deben ser los mismos trabajadores.

dias_linea <- panel |>
  summarise(estaciones = n(),
            pax   = sum(pax),
            pagos = sum(pax_pagos),
            franq = sum(pax_franq),
            .by = c(linea, fecha)) |>
  mutate(normal = median(pax), .by = linea) |>
  mutate(ratio = pax / normal,
         pct_pagos = pagos / pmax(pax, 1))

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


sin_medicion <- filter(dias_linea, ratio < 0.05)

count(sin_medicion, linea)

# Los 63 de la D son tres cosas distintas:
#   2023-10-22 y 2023-11-19, elecciones, con la red entera caída
#   2024-01-08 a 2024-03-06, la línea cerrada por obra, con la reapertura
#     visible día a día al final y ningún pasaje pagado en todo el período
#   2025-04-10 y 2026-02-19, paros
sin_medicion |> filter(linea == "D") |> arrange(fecha) |> print(n = Inf)

sin_medicion |>
  filter(fecha %in% as.Date(c("2023-10-22", "2023-11-19", "2025-04-10", "2026-02-19"))) |>
  arrange(fecha, linea)

dias_ok <- dias_linea |> filter(ratio >= 0.05) |> select(linea, fecha)

nrow(dias_ok)
nrow(dias_linea)


# Huecos por estación ----------------------------------------------------

# La grilla se completa solo sobre los días en que la línea operó con nivel 
# de actividad mayor a 0,05. 
# Si no, los 59 días de la D cerrada aparecen como dieciséis cierres de estación a la vez.

presencia <- panel |>
  distinct(linea, estacion, estacion_id) |>
  left_join(dias_ok, by = "linea", relationship = "many-to-many") |>
  left_join(transmute(panel, linea, estacion, fecha, pax),
            by = c("linea", "estacion", "fecha")) |>
  mutate(pax = coalesce(pax, 0)) |>
  mutate(normal = median(pax), .by = c(linea, estacion)) |>
  mutate(presente = pax >= 0.05 * normal) |>
  arrange(linea, estacion, fecha)

episodios <- presencia |>
  group_by(linea, estacion, estacion_id) |>
  mutate(tramo = data.table::rleid(presente)) |>
  group_by(linea, estacion, estacion_id, tramo, presente) |>
  summarise(desde = min(fecha), hasta = max(fecha), dias = n(), .groups = "drop") |>
  filter(!presente) |>
  select(-tramo, -presente)

# Antes de fijar el piso, la distribución de largos
episodios |> count(dias) |> arrange(dias) |> print(n = 40)

episodios |> arrange(dias)

# Piso de cierre para descartar dias individuales de paro, 
# eventos especiales, apertura de molinetes, etc. 

piso_cierre <- 7  # 7 dias minimo para contarlo

detectados <- episodios |> filter(dias >= piso_cierre) |> arrange(desde)
detectados |> print(n = Inf)

# Save data ------------------------------------------------------

write_csv(dias_linea, "data/processed/dias_linea.csv")
write_csv(dias_ok,    "data/processed/dias_ok.csv")
write_csv(presencia,  "data/processed/presencia.csv")
write_csv(episodios,  "data/processed/episodios.csv")