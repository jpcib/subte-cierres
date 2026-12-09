# DEPRECADO. Lo reemplaza scripts/05-reapertura-v2.R.
# El contrafáctico de red se rompe cuando falta una línea: notas/bitacora_02.md,
# "El hueco de la D". Queda porque las entradas viejas citan sus secciones.

# Etapa 3: cuando la estación reabre, ¿vuelve la misma cantidad de gente?
# El relato y los resultados están en notas/bitacora_01.md, entradas del
# 2026-12-04 "Etapa 3: cuando la estación reabre" y 2026-12-04 (seguimiento)
# "La curva no tiene asíntota adentro del panel".

library(tidyverse)
library(sf)
options(scipen = 999)
presencia <- read_csv("data/processed/presencia.csv")
episodios <- read_csv("data/processed/episodios.csv")

serie <- presencia |>
  filter(presente) |>
  select(linea, estacion, estacion_id, fecha, pax)

fin_serie <- max(serie$fecha)


# Setup repetido del 04 --------------------------------------------------
# A mano y entero. No hay R/comun.R.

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
  left_join(rename(ids, estacion_id = id, linea = linea), by = "estacion_id") |>
  left_join(select(ids, otra_id = id, otra_linea = linea, otra = estacion), by = "otra_id") |>
  mutate(misma_linea = linea == otra_linea)

estacional_linea <- serie |>
  mutate(anio = year(fecha), mes = month(fecha)) |>
  summarise(pax = sum(pax), .by = c(linea, anio, mes, fecha)) |>
  summarise(pax = median(pax), .by = c(linea, anio, mes)) |>
  mutate(nivel = median(pax), .by = c(linea, anio)) |>
  summarise(indice = median(pax / nivel), .by = c(linea, mes))

idx_dia <- tibble(fecha = seq(min(serie$fecha), max(serie$fecha), by = "day")) |>
  mutate(mes = month(fecha)) |>
  left_join(estacional_linea, by = "mes", relationship = "many-to-many")


# Eventos terminados -----------------------------------------------------
# 20 de los 25. Facultad de Medicina se cae adentro del loop. Quedan 19.

terminados <- episodios |>
  filter(dias >= 7, hasta < fin_serie - 2) |>
  arrange(desde)

nrow(terminados)
print(terminados, n = Inf)


# Vuelve la gente? -------------------------------------------------------
# Ventana de 60 días como piso: promedia la rampa.

ventana <- 28  # días previos, igual que en el 04
rampa   <- 0   # días descartados después de la reapertura. OLD 
largo   <- 60  # ventana post

# Dos tramos contra la misma ventana previa. El "dur" no hace falta para la
# etapa 3: está para que este setup tenga que coincidir con el 04 o avisar.
reapertura <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev  <- terminados[k, ]
  pre <- seq(ev$desde - ventana, ev$desde - 1, by = "day")

  cerca <- distancias |> filter(estacion_id == ev$estacion_id, metros <= 1000) |> pull(otra_id)
  lejos <- distancias |> filter(estacion_id == ev$estacion_id,
                                between(metros, 1500, 3000)) |> pull(otra_id)

  # sin esto seq() tira error con from > to. ver diagnóstico 2
  ini_post <- ev$hasta + rampa + 1
  fin_post <- min(ev$hasta + rampa + largo, fin_serie)

  tramos <- list(dur = seq(ev$desde, ev$hasta, by = "day"))
  if (ini_post <= fin_post) tramos$post <- seq(ini_post, fin_post, by = "day")

  map_dfr(names(tramos), function(nombre) {
    vent <- tramos[[nombre]]
    # el piso corre solo para el post: el dur ya pasó el de 7 días
    if (nombre == "post" && length(vent) < 20) return(tibble())

    d <- serie |>
      filter(fecha %in% c(pre, vent)) |>
      mutate(tramo = if_else(fecha %in% pre, "pre", "x")) |>
      summarise(pax = sum(pax) / n_distinct(fecha), .by = c(estacion_id, tramo)) |>
      pivot_wider(names_from = tramo, values_from = pax)

    base <- d$pre[d$estacion_id == ev$estacion_id]
    if (length(base) == 0 || is.na(base)) return(tibble())

    # durante el cierre la estación no tiene filas en serie: nivel 0, no NA
    nivel <- d$x[d$estacion_id == ev$estacion_id]
    if (length(nivel) == 0 || is.na(nivel)) nivel <- 0

    # para ver reaperturas parciales en el diagnóstico 2
    medidos <- serie |>
      filter(estacion_id == ev$estacion_id, fecha %in% vent) |>
      summarise(n = n_distinct(fecha)) |> pull(n)

    t <- serie |>
      filter(fecha %in% c(pre, vent), linea != ev$linea) |>
      mutate(tramo = if_else(fecha %in% pre, "pre", "x")) |>
      summarise(pax = sum(pax) / n_distinct(fecha), .by = tramo)
    f <- t$pax[t$tramo == "x"] / t$pax[t$tramo == "pre"]

    s <- idx_dia |>
      filter(fecha %in% c(pre, vent)) |>
      mutate(tramo = if_else(fecha %in% pre, "pre", "x")) |>
      summarise(indice = mean(indice), .by = c(linea, tramo)) |>
      pivot_wider(names_from = tramo, values_from = indice) |>
      mutate(ratio = x / pre)

    ratio_otras <- mean(s$ratio[s$linea != ev$linea])
    tend_base   <- f * s$ratio[s$linea == ev$linea] / ratio_otras

    # cada vecina por la estacionalidad de su propia línea, igual que el 04
    dv <- d |>
      filter(!is.na(pre), !is.na(x)) |>
      left_join(select(ids, estacion_id = id, linea), by = "estacion_id") |>
      left_join(select(s, linea, ratio), by = "linea") |>
      mutate(tendencia = f * ratio / ratio_otras)

    vc <- filter(dv, estacion_id %in% cerca)
    vl <- filter(dv, estacion_id %in% lejos)

    tibble(linea = ev$linea, estacion = ev$estacion, desde = ev$desde,
           hasta = ev$hasta, dias = ev$dias, tramo = nombre,
           dias_tramo = length(vent), medidos, base, nivel, red = f, tend_base,
           recuperado  = nivel / (base * tend_base),
           vecinas_pct = sum(vc$x - vc$pre * vc$tendencia) / sum(vc$pre * vc$tendencia),
           lejos_pct   = sum(vl$x - vl$pre * vl$tendencia) / sum(vl$pre * vl$tendencia))
  })
})

recuperacion <- filter(reapertura, tramo == "post") |> arrange(desde)

# base y nivel son entradas por día. Los crudos y cuánto trabaja la
# corrección, en bitácora "Los números crudos, y cuánto trabaja la corrección".
recuperacion |>
  select(linea, estacion, desde, hasta, dias, base, nivel, recuperado,
         vecinas_pct, lejos_pct) |>
  print(n = Inf)

recuperacion |>
  summarise(n = n(), mediana = median(recuperado),
            p25 = quantile(recuperado, .25), p75 = quantile(recuperado, .75))

ggplot(recuperacion, aes(dias, recuperado)) +
  geom_hline(yintercept = 1, linewidth = 0.3) +
  geom_point(size = 1.2) +
  labs(x = "días de cierre", y = "nivel post sobre nivel previo")


# El chequeo de la etapa 2 -----------------------------------------------
# Si la gente volvió, las vecinas tienen que soltar. El tramo dur tiene que
# reproducir el 04. Bitácora, "Las vecinas sueltan lo que absorbieron".

reapertura |>
  summarise(n = n(), vecinas = median(vecinas_pct), lejos = median(lejos_pct),
            .by = tramo)

reapertura |>
  select(estacion, desde, tramo, vecinas_pct, lejos_pct) |>
  pivot_wider(names_from = tramo, values_from = c(vecinas_pct, lejos_pct)) |>
  mutate(soltado = vecinas_pct_dur - vecinas_pct_post) |>
  arrange(desc(soltado)) |>
  print(n = Inf)

reapertura |>
  ggplot(aes(tramo, vecinas_pct * 100, group = interaction(estacion, desde))) +
  geom_hline(yintercept = 0, linewidth = 0.3) +
  geom_line(alpha = 0.4) +
  geom_point(size = 1) +
  scale_x_discrete(limits = c("dur", "post")) +
  labs(x = NULL, y = "exceso en las vecinas a 1000 m (%)")


# 1. Alcanza la rampa de 7 días? -----------------------------------------
# No alcanza, y este fue el que lo detectó. Sin corregir por tendencia: acá
# importa la forma. Queda porque fue el camino; la medida buena es el 1b.

rampa_chequeo <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev  <- terminados[k, ]
  pre <- seq(ev$desde - ventana, ev$desde - 1, by = "day")

  base <- serie |>
    filter(estacion_id == ev$estacion_id, fecha %in% pre) |>
    summarise(pax = sum(pax) / n_distinct(fecha)) |> pull(pax)
  if (length(base) == 0 || is.na(base)) return(tibble())

  serie |>
    filter(estacion_id == ev$estacion_id, fecha > ev$hasta, fecha <= ev$hasta + 56) |>
    mutate(semana = as.integer((as.numeric(fecha - ev$hasta) - 1) %/% 7 + 1)) |>
    summarise(pax = sum(pax) / n_distinct(fecha), dias = n_distinct(fecha), .by = semana) |>
    mutate(estacion = ev$estacion, desde = ev$desde, nivel = pax / base)
})

rampa_chequeo |>
  summarise(n = n(), mediana = median(nivel), dias = median(dias), .by = semana) |>
  arrange(semana)

ggplot(rampa_chequeo, aes(semana, nivel, group = interaction(estacion, desde))) +
  geom_hline(yintercept = 1, linewidth = 0.3) +
  geom_line(alpha = 0.4) +
  scale_x_continuous(breaks = 1:8) +
  labs(x = "semana desde la reapertura", y = "nivel sobre el previo")


# 1b. La curva semanal ---------------------------------------------------
# La medida de la etapa 3. Cada punto es un recuperado semanal con la misma
# corrección que el resto del script, más el placebo de la banda lejana en la
# misma pasada. Bitácora, seguimiento, "La curva".

semanas <- 24
tol     <- 0.05  # solo lo usa el bloque roto de más abajo

curva <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev  <- terminados[k, ]
  pre <- seq(ev$desde - ventana, ev$desde - 1, by = "day")

  cerca <- distancias |> filter(estacion_id == ev$estacion_id, metros <= 1000) |> pull(otra_id)
  lejos <- distancias |> filter(estacion_id == ev$estacion_id,
                                between(metros, 1500, 3000)) |> pull(otra_id)

  map_dfr(1:semanas, function(w) {
    vent <- seq(ev$hasta + 7 * (w - 1) + 1, ev$hasta + 7 * w, by = "day")
    if (max(vent) > fin_serie) return(tibble())

    d <- serie |>
      filter(fecha %in% c(pre, vent)) |>
      mutate(tramo = if_else(fecha %in% pre, "pre", "x")) |>
      summarise(pax = sum(pax) / n_distinct(fecha), .by = c(estacion_id, tramo)) |>
      pivot_wider(names_from = tramo, values_from = pax)

    base <- d$pre[d$estacion_id == ev$estacion_id]
    if (length(base) == 0 || is.na(base)) return(tibble())

    nivel <- d$x[d$estacion_id == ev$estacion_id]
    if (length(nivel) == 0 || is.na(nivel)) nivel <- 0

    t <- serie |>
      filter(fecha %in% c(pre, vent), linea != ev$linea) |>
      mutate(tramo = if_else(fecha %in% pre, "pre", "x")) |>
      summarise(pax = sum(pax) / n_distinct(fecha), .by = tramo)
    f <- t$pax[t$tramo == "x"] / t$pax[t$tramo == "pre"]

    s <- idx_dia |>
      filter(fecha %in% c(pre, vent)) |>
      mutate(tramo = if_else(fecha %in% pre, "pre", "x")) |>
      summarise(indice = mean(indice), .by = c(linea, tramo)) |>
      pivot_wider(names_from = tramo, values_from = indice) |>
      mutate(ratio = x / pre)

    ratio_otras <- mean(s$ratio[s$linea != ev$linea])
    tend_base   <- f * s$ratio[s$linea == ev$linea] / ratio_otras

    dv <- d |>
      filter(!is.na(pre), !is.na(x)) |>
      left_join(select(ids, estacion_id = id, linea), by = "estacion_id") |>
      left_join(select(s, linea, ratio), by = "linea") |>
      mutate(tendencia = f * ratio / ratio_otras)

    vc <- filter(dv, estacion_id %in% cerca)
    vl <- filter(dv, estacion_id %in% lejos)

    tibble(estacion = ev$estacion, desde = ev$desde, dias = ev$dias,
           semana = w, nivel = nivel / (base * tend_base),
           vecinas_pct = sum(vc$x - vc$pre * vc$tendencia) / sum(vc$pre * vc$tendencia),
           lejos_pct   = sum(vl$x - vl$pre * vl$tendencia) / sum(vl$pre * vl$tendencia))
  })
})

curva |>
  summarise(n = n(), nivel = median(nivel), vecinas = median(vecinas_pct),
            lejos = median(lejos_pct), .by = semana) |>
  arrange(semana) |>
  print(n = Inf)

# test: si la cola fuera deriva del contrafáctico, las dos pendientes coinciden
curva |>
  summarise(nivel = median(nivel), lejos = median(lejos_pct), .by = semana) |>
  filter(semana >= 9) |>
  summarise(pendiente_nivel = coef(lm(nivel ~ semana))[2],
            pendiente_placebo = coef(lm(lejos ~ semana))[2])

curva |>
  summarise(nivel = median(nivel), lejos = median(lejos_pct),
            vecinas = median(vecinas_pct), .by = semana) |>
  pivot_longer(-semana) |>
  ggplot(aes(semana, value, colour = name)) +
  geom_hline(yintercept = c(0, 1), linewidth = 0.3) +
  geom_line(linewidth = 0.8) +
  labs(x = "semana desde la reapertura", y = NULL, colour = NULL)


# 1c. Contrafáctico local y panel balanceado -----------------------------
# Descarta composición y aplica el control local evento por evento. Bitácora,
# seguimiento, "El 1c: no es composición, y la corrección local tampoco alcanza".

completos <- curva |> count(estacion, desde) |> filter(n == semanas)

curva |>
  mutate(local = nivel / (1 + lejos_pct)) |>
  semi_join(completos, by = c("estacion", "desde")) |>
  summarise(n = n(), nivel = median(nivel), local = median(local),
            vecinas = median(vecinas_pct), lejos = median(lejos_pct),
            .by = semana) |>
  arrange(semana) |>
  print(n = Inf)

# test: si la cola fuera composición, con el panel balanceado se aplana
curva |>
  mutate(local = nivel / (1 + lejos_pct)) |>
  semi_join(completos, by = c("estacion", "desde")) |>
  summarise(nivel = median(nivel), local = median(local), .by = semana) |>
  filter(semana >= 9) |>
  summarise(pendiente_nivel = coef(lm(nivel ~ semana))[2],
            pendiente_local = coef(lm(local ~ semana))[2])


# 1d. Los números del post -----------------------------------------------
# El corte es la semana 12. De ahí en adelante la corrección se degrada y el
# panel se angosta. Bitácora, seguimiento, "Hasta dónde da el panel".

curva |>
  mutate(local = nivel / (1 + lejos_pct)) |>
  semi_join(completos, by = c("estacion", "desde")) |>
  filter(semana %in% c(1, 4, 8, 12, 16, 24)) |>
  summarise(n = n(), nivel = median(nivel), local = median(local),
            vecinas = median(vecinas_pct), .by = semana) |>
  arrange(semana)


# 1e. Denominador interanual --------------------------------------------
# Mismo período, 52 y 104 semanas antes, en vez de los 28 días previos. Mata
# la estacionalidad por construcción, incluida la propia de cada estación, y
# cuesta eventos. No reemplaza al principal: se compara al lado. Bitácora,
# seguimiento, "El denominador interanual".

# weeks(52) y no years(1): 364 días exactos conservan el día de la semana, que
# es el eje que nada más corrige. La deriva de calendario se la come el índice.
largos_ep <- filter(episodios, dias >= 7)

interanual <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  a  <- ev$hasta + rampa + 1
  b  <- min(a + largo - 1, fin_serie)
  if (a > b) return(tibble())
  vent <- seq(a, b, by = "day")

  cerca <- distancias |> filter(estacion_id == ev$estacion_id, metros <= 1000) |> pull(otra_id)
  lejos <- distancias |> filter(estacion_id == ev$estacion_id,
                                between(metros, 1500, 3000)) |> pull(otra_id)

  # si la propia o una vecina cerró en la ventana del año anterior, ese año no
  # sirve de denominador
  sucias <- c(ev$estacion_id,
              distancias |> filter(estacion_id == ev$estacion_id, metros <= 1500) |> pull(otra_id))

  anios <- map(c(52, 104), function(w) {
    pa <- a - weeks(w); pb <- b - weeks(w)
    if (pa < min(serie$fecha)) return(NULL)
    if (nrow(filter(largos_ep, estacion_id %in% sucias, desde <= pb, hasta >= pa)) > 0) return(NULL)
    seq(pa, pb, by = "day")
  }) |> compact()

  if (length(anios) == 0) return(tibble())
  pre <- reduce(anios, c, .init = as.Date(character()))

  d <- serie |>
    filter(fecha %in% c(pre, vent)) |>
    mutate(tramo = if_else(fecha %in% pre, "pre", "x")) |>
    summarise(pax = sum(pax) / n_distinct(fecha), .by = c(estacion_id, tramo)) |>
    pivot_wider(names_from = tramo, values_from = pax)

  base <- d$pre[d$estacion_id == ev$estacion_id]
  if (length(base) == 0 || is.na(base)) return(tibble())

  nivel <- d$x[d$estacion_id == ev$estacion_id]
  if (length(nivel) == 0 || is.na(nivel)) nivel <- 0

  t <- serie |>
    filter(fecha %in% c(pre, vent), linea != ev$linea) |>
    mutate(tramo = if_else(fecha %in% pre, "pre", "x")) |>
    summarise(pax = sum(pax) / n_distinct(fecha), .by = tramo)
  f <- t$pax[t$tramo == "x"] / t$pax[t$tramo == "pre"]

  s <- idx_dia |>
    filter(fecha %in% c(pre, vent)) |>
    mutate(tramo = if_else(fecha %in% pre, "pre", "x")) |>
    summarise(indice = mean(indice), .by = c(linea, tramo)) |>
    pivot_wider(names_from = tramo, values_from = indice) |>
    mutate(ratio = x / pre)

  ratio_otras <- mean(s$ratio[s$linea != ev$linea])
  tend_base   <- f * s$ratio[s$linea == ev$linea] / ratio_otras

  dv <- d |>
    filter(!is.na(pre), !is.na(x)) |>
    left_join(select(ids, estacion_id = id, linea), by = "estacion_id") |>
    left_join(select(s, linea, ratio), by = "linea") |>
    mutate(tendencia = f * ratio / ratio_otras)

  vc <- filter(dv, estacion_id %in% cerca)
  vl <- filter(dv, estacion_id %in% lejos)

  tibble(linea = ev$linea, estacion = ev$estacion, desde = ev$desde, dias = ev$dias,
         anios = length(anios), dias_pre = length(pre), base, nivel, red = f, tend_base,
         recuperado  = nivel / (base * tend_base),
         vecinas_pct = sum(vc$x - vc$pre * vc$tendencia) / sum(vc$pre * vc$tendencia),
         lejos_pct   = sum(vl$x - vl$pre * vl$tendencia) / sum(vl$pre * vl$tendencia))
})

print(arrange(interanual, desde), n = Inf)

# ratio tiene que dar ~1 en todas las líneas: mismos meses de los dos lados,
# así que tend_base colapsa a red. Si no, algo se corrió.
interanual |> summarise(n = n(), mediana_tb_sobre_red = median(tend_base / red))

interanual |>
  summarise(n = n(), mediana = median(recuperado),
            p25 = quantile(recuperado, .25), p75 = quantile(recuperado, .75))

# quiénes se cayeron y por qué
anti_join(terminados, interanual, by = c("estacion", "desde")) |>
  select(linea, estacion, desde, hasta)

# el test: los dos estimadores sobre los mismos eventos
recuperacion |>
  select(estacion, desde, previo = recuperado) |>
  inner_join(select(interanual, estacion, desde, anios, interanual = recuperado),
             by = c("estacion", "desde")) |>
  mutate(dif = interanual - previo) |>
  arrange(dif) |>
  print(n = Inf)

recuperacion |>
  select(estacion, desde, previo = recuperado) |>
  inner_join(select(interanual, estacion, desde, interanual = recuperado),
             by = c("estacion", "desde")) |>
  summarise(n = n(), previo = median(previo), interanual = median(interanual),
            r = cor(previo, interanual))


# OJO: DE ACA HASTA EL FIN DEL BLOQUE, LOS NUMEROS ESTAN MAL -------------
# La regla es autorreferencial y el estimador sigue a la ventana, no al dato.
# Queda por si la curva resulta aplanarse. Bitácora, seguimiento,
# "estabiliza estaba roto".

curva |>
  summarise(ultima = max(semana), .by = c(estacion, desde)) |>
  filter(ultima < semanas) |>
  arrange(ultima)

asintota <- curva |>
  filter(semana > semanas - 4) |>
  summarise(asintota = median(nivel), sem = n(), .by = c(estacion, desde)) |>
  filter(sem >= 3) |>
  select(-sem)

estabiliza <- curva |>
  left_join(asintota, by = c("estacion", "desde")) |>
  mutate(cerca = abs(nivel / asintota - 1) <= tol) |>
  arrange(estacion, desde, desc(semana)) |>
  mutate(sostenido = cumall(cerca), .by = c(estacion, desde)) |>
  filter(sostenido) |>
  summarise(semana = min(semana), asintota = first(asintota), .by = c(estacion, desde))

estabiliza |>
  summarise(n = n(), mediana_semana = median(semana),
            p25 = quantile(semana, .25), p75 = quantile(semana, .75),
            dias = median(semana) * 7, asintota = median(asintota))

print(arrange(estabiliza, semana), n = Inf)

anti_join(distinct(curva, estacion, desde), estabiliza, by = c("estacion", "desde"))

curva |>
  filter(semana > semanas - 4) |>
  summarise(pendiente = coef(lm(nivel ~ semana))[2], .by = c(estacion, desde)) |>
  summarise(n = n(), mediana = median(pendiente), suben = sum(pendiente > 0))

recuperacion |>
  select(estacion, desde, recuperado) |>
  left_join(estabiliza, by = c("estacion", "desde")) |>
  mutate(brecha = asintota - recuperado) |>
  arrange(desc(brecha)) |>
  print(n = Inf)

ggplot(curva, aes(semana, nivel, group = interaction(estacion, desde))) +
  geom_hline(yintercept = 1, linewidth = 0.3) +
  geom_line(alpha = 0.3) +
  geom_line(data = ~ summarise(.x, nivel = median(nivel), .by = semana),
            aes(group = 1), linewidth = 0.9) +
  scale_x_continuous(breaks = seq(2, semanas, 2)) +
  labs(x = "semana desde la reapertura", y = "nivel sobre el esperado")


# 2. Ventanas truncadas --------------------------------------------------
# Las tres salen vacías o con lo previsto. Bitácora, "Lo que salió limpio".

filter(recuperacion, dias_tramo < largo)

# Facultad de Medicina tiene que aparecer acá, pero por la ventana previa
anti_join(terminados, recuperacion, by = c("estacion", "desde"))

# reaperturas parciales: un hueco en la ventana infla el nivel
recuperacion |>
  filter(medidos < dias_tramo) |>
  select(estacion, desde, dias_tramo, medidos, recuperado)


# 3. Los que no vuelven a su nivel ---------------------------------------
# Los dos por encima de 1 son los dos con el post contaminado. Bitácora,
# "Los cierres se pisan entre sí".

recuperacion |>
  filter(recuperado < 0.9 | recuperado > 1.1) |>
  select(linea, estacion, desde, dias, base, nivel, recuperado, vecinas_pct) |>
  arrange(recuperado)

# test del hábito: si los cierres largos vuelven más abajo, el hábito se muda.
# No se muda. Bitácora, "La hipótesis del cambio de modo".
recuperacion |>
  mutate(largo_cierre = cut(dias, c(0, 60, 100, 150, 250))) |>
  summarise(n = n(), mediana = median(recuperado), .by = largo_cierre) |>
  arrange(largo_cierre)
