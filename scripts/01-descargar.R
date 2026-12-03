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
