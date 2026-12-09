dir.create("data", showWarnings = FALSE)
library(tidyverse)
library(jsonlite)

recursos <- fromJSON(
  "https://data.buenosaires.gob.ar/api/3/action/package_show?id=subte-viajes-molinetes"
)$result$resources %>%
  as_tibble() %>%
  select(name, fileName, format, url, metadata_modified) %>%
  arrange(name)

print(recursos, n = Inf)

zips <- recursos %>%
  filter(format == "ZIP", str_detect(fileName, "202[3-6]"))

for (i in seq_len(nrow(zips))) {
  curl::multi_download(zips$url, file.path("data", zips$fileName), resume = TRUE)
}

for (z in list.files("data", "\\.zip$", full.names = TRUE)) {
  unzip(z, exdir = file.path("data", tools::file_path_sans_ext(basename(z))))
}

#file.remove(list.files("data", "\\.zip$", full.names = TRUE))


# Estaciones ----------------------------------------------------------------

geo <- fromJSON(
  "https://data.buenosaires.gob.ar/api/3/action/package_show?id=subte-estaciones"
)$result$resources %>%
  as_tibble() %>%
  filter(str_detect(str_to_lower(format), "geojson"))

print(select(geo, name, fileName, format, url), n = Inf)

est_url <- geo %>% filter(str_detect(str_to_lower(name), "estacion")) %>% pull(url)
stopifnot("no encontré el recurso de estaciones en subte-estaciones" = length(est_url) == 1)
curl::multi_download(est_url, "data/estaciones-de-subte.geojson", resume = TRUE)

# el 03 y R/setup.R esperan estas tres columnas: si el portal cambia el esquema,
# que falle acá.
stopifnot(all(c("id", "estacion", "linea") %in%
                names(sf::st_read("data/estaciones-de-subte.geojson", quiet = TRUE))))

# El mapa de las líneas ("Líneas de Subte") está en el mismo dataset. Todavía no
# lo lee nadie, así que no se baja.
