
# Figures
recursos <- jsonlite::fromJSON(
  "https://data.buenosaires.gob.ar/api/3/action/package_show?id=subte-viajes-molinetes"
)$result$resources |> as_tibble()

url <- recursos |> filter(str_detect(fileName, "precio-del-boleto"), format == "CSV") |> pull(url)
download.file(url, "data/registro-historico-del-precio-del-boleto.csv", mode = "wb")