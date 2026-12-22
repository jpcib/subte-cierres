# Etapa 2, v2: cuando una estación cierra, ¿a dónde se va la gente?
# Reemplaza al 04. Por qué, y los números, en la bitácora de notas/.
#
# Mismo estimador que la etapa 3: cociente de cocientes contra la banda de
# control de 1500 a 3000 m, en las mismas fechas. Sale el contrafáctico de red
# del 04 (f, índice estacional por línea, sesgo), que se rompe cuando falta
# una línea. Bitácora, "El hueco de la D".
#
# Dos cosas que el v1 medía y este no puede:
#   - bandas de 1500 a 3000 m. Esa banda ahora ES el control, así que la
#     absorción ahí da cero por construcción, no por evidencia. Lo que queda
#     es el anillo de 1000 a 1500 como chequeo de que ya murió antes.
#   - el placebo de banda lejana del diagnóstico 7 del v1, por lo mismo.
#
# La sección 2 es código idéntico al del 05-v2, sección 2a, a propósito: los
# dos scripts lo corren por separado y tests/test-consistencia.R compara las
# cifras de los dos logs. Consistencia chequeada, no por construcción.

source("R/setup.R")

nrow(terminados)  # 20. Facultad de Medicina se cae sola: su pre está adentro del cierre de la D
nrow(largos_ep)   # los de más son cierres sin terminar al final de la serie: sección 6


# 1. Absorción durante el cierre -----------------------------------------
# El número de la etapa 2. `vecinas_pct` es el exceso de las vecinas a 1000 m
# sobre su propio esperado; `absorbe_1000`, el mismo exceso medido en entradas
# de la cerrada. `absorbe_todas` es sin la regla de exclusión.

durante <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  estimar(ev, previa(ev), seq(ev$desde, ev$hasta, by = "day"))
})

durante |>
  select(linea, estacion, desde, dias, base, nivel, crudo, n_lejos, peso_max,
         n_vec, n_vec_todas, vecinas_pct, absorbe_1000, absorbe_todas,
         absorbe_anillo, sucio) |>
  print(n = Inf)

durante |>
  summarise(n = n(), con_vecinas = sum(!is.na(vecinas_pct)),
            vecinas_med = median(vecinas_pct, na.rm = TRUE),
            absorbe_med = median(absorbe_1000, na.rm = TRUE),
            todas_med = median(absorbe_todas, na.rm = TRUE),
            anillo_med = median(absorbe_anillo, na.rm = TRUE))
agregar(durante, NULL)

# Limpios contra sucios: otro cierre de 7 días o más a menos de 1500 m con
# algún día adentro de las ventanas.
agregar(durante, sucio)


# 1b. Vecinas que no suben -----------------------------------------------
# test: si es temporada y no el cierre, el mismo período un año antes da igual.
# Bitácora, "Vecinas que no suben". Frena si cambia la lista.

# cortes de línea entera, hoy solo la D de 2024
cortes <- read_csv("data/processed/dias_linea.csv", show_col_types = FALSE) |>
  filter(ratio < 0.05) |>
  arrange(linea, fecha) |>
  mutate(tramo = cumsum(c(1, diff(fecha) != 1)), .by = linea) |>
  summarise(desde = min(fecha), hasta = max(fecha), dias = n(), .by = c(linea, tramo)) |>
  filter(dias >= 7)
stopifnot("apareció otro corte de línea" = nrow(cortes) == 1, cortes$linea == "D")

# año limpio: sin cierres a 1500 m, a más de 60 días de un corte de línea y con
# el 80% de los días medidos
anio_limpio <- function(ev) {
  cerca <- c(ev$estacion_id,
             distancias |> filter(estacion_id == ev$estacion_id, metros <= 1500) |> pull(otra_id))
  for (d in c(364, 728)) {
    pre  <- previa(ev) - d
    vent <- seq(ev$desde, ev$hasta, by = "day") - d
    if (min(pre) < ini_serie) next
    choca <- filter(largos_ep, estacion_id %in% cerca, desde <= max(vent), hasta >= min(pre))
    corte <- filter(cortes, desde <= max(vent), hasta + 60 >= min(pre))
    cubre <- min(mean(!is.na(mat[as.character(ev$estacion_id), as.character(pre)])),
                 mean(!is.na(mat[as.character(ev$estacion_id), as.character(vent)])))
    if (nrow(choca) == 0 && nrow(corte) == 0 && cubre >= 0.8) return(d)
  }
  NA_real_
}

inesperados <- filter(durante, vecinas_pct < 0.05)  # un desvío del placebo de las vecinas
stopifnot("cambió la lista de cierres con vecinas que no suben" =
            setequal(inesperados$estacion, c("GENERAL SAN MARTIN", "PASTEUR", "PUEYRREDON", "URUGUAY")))

# mismas vecinas en los dos años. NA: sin año limpio
vecinas_de <- function(ev) {
  estimar(ev, previa(ev), seq(ev$desde, ev$hasta, by = "day"), detalle = TRUE) |>
    filter(metros <= 1000, !excluida) |>
    select(estacion_id, esperado_est, exceso)
}
map_dfr(seq_len(nrow(inesperados)), function(k) {
  ev <- semi_join(terminados, inesperados[k, ], by = c("estacion", "desde"))
  d  <- anio_limpio(ev)
  comun <- if (is.na(d)) tibble() else
    inner_join(vecinas_de(ev), vecinas_de(mutate(ev, desde = desde - d, hasta = hasta - d)),
               by = "estacion_id", suffix = c("", "_antes"))
  tibble(estacion = ev$estacion, desde = ev$desde, ref = d,
         n_vec = inesperados$n_vec[k], vecinas_pct = inesperados$vecinas_pct[k],
         n_comun = nrow(comun),
         ahora = if (nrow(comun)) sum(comun$exceso) / sum(comun$esperado_est) else NA_real_,
         antes = if (nrow(comun)) sum(comun$exceso_antes) / sum(comun$esperado_est_antes) else NA_real_) |>
    mutate(dif = ahora - antes)
}) |>
  print()


# 2. Hasta dónde llega la absorción --------------------------------------
# Banda sin estaciones en el mapa: cero, no hay dónde entrar. Con estaciones
# pero ninguna usable: NA. Tres versiones: con la exclusión del control, ídem
# sin balancear, y la vieja que solo sacaba las cerradas.

bandas_dist <- c(0, 400, 700, 1000, 1250, 1500)
# cut() deja afuera los 0 m y vec los cuenta. Hoy el par más cercano está a
# 11 m: si aparece uno a 0, que frene
stopifnot("par de estaciones a 0 m" = all(distancias$metros > 0))

det_durante <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  estimar(ev, previa(ev), seq(ev$desde, ev$hasta, by = "day"), detalle = TRUE)
})

# chequeo: la suma por estación tiene que dar absorbe_1000
det_durante |>
  filter(!excluida, metros <= 1000) |>
  summarise(chk = sum(exceso) / first(esperado), .by = c(estacion, desde)) |>
  inner_join(select(durante, estacion, desde, absorbe_1000), by = c("estacion", "desde")) |>
  summarise(n = n(), max_dif = max(abs(chk - absorbe_1000)))

eventos_det <- distinct(det_durante, estacion, desde, esperado)
grilla <- eventos_det |>
  left_join(select(terminados, estacion, desde, estacion_id), by = c("estacion", "desde")) |>
  cross_join(tibble(banda = cut(bandas_dist[-1], bandas_dist))) |>
  left_join(distancias |>
              filter(metros < 1500) |>
              mutate(banda = cut(metros, bandas_dist)) |>
              distinct(estacion_id, banda) |>
              mutate(hay = TRUE),
            by = c("estacion_id", "banda"))

# balanceado: solo eventos con dato en todas las bandas, para que el
# acumulado no cambie de muestra entre radios. `sin_estacion` son los ceros
# estructurales: la banda no tiene ninguna estación en el mapa, así que ese
# cero no es una medición. Sin eso, (0,400] no se puede leer.
perfil_radio <- function(sacar, balanceado = TRUE) {
  absorcion <- det_durante |>
    filter(!{{ sacar }}) |>
    mutate(banda = cut(metros, bandas_dist)) |>
    summarise(abs_banda = sum(exceso) / first(esperado), .by = c(estacion, desde, banda))
  grilla |>
    left_join(absorcion, by = c("estacion", "desde", "banda")) |>
    mutate(abs_banda = case_when(!is.na(abs_banda) ~ abs_banda, is.na(hay) ~ 0, .default = NA_real_)) |>
    arrange(estacion, desde, banda) |>
    mutate(acum = cumsum(abs_banda), .by = c(estacion, desde)) |>
    filter(!balanceado | all(!is.na(abs_banda)), .by = c(estacion, desde)) |>
    summarise(con_dato = sum(!is.na(abs_banda)), sin_estacion = sum(is.na(hay)),
              banda_med = median(abs_banda, na.rm = TRUE),
              banda_agr = sum((abs_banda * esperado)[!is.na(abs_banda)]) / sum(esperado[!is.na(abs_banda)]),
              acum_med = median(acum, na.rm = TRUE), con_acum = sum(!is.na(acum)),
              acum_agr = sum((acum * esperado)[!is.na(acum)]) / sum(esperado[!is.na(acum)]),
              .by = banda)
}

perfil_radio(excluida)         # exclusión del control
perfil_radio(excluida, FALSE)  # ídem, todos los eventos con dato en cada banda
perfil_radio(cerrada)          # la vieja: solo las cerradas


# 2b. La definición del v1 -----------------------------------------------
# El titular del v1 eran las dos vecinas más cercanas de la misma línea, no un
# radio. Es otra definición, no otro resultado: va como robustez.

dos_vecinas <- det_durante |>
  filter(!excluida) |>
  left_join(select(terminados, estacion, desde, cerrada_id = estacion_id),
            by = c("estacion", "desde")) |>
  left_join(select(distancias, cerrada_id = estacion_id, estacion_id = otra_id, misma_linea),
            by = c("cerrada_id", "estacion_id")) |>
  filter(misma_linea) |>
  slice_min(metros, n = 2, by = c(estacion, desde)) |>
  summarise(vecinas = n(), metros_max = max(metros),
            abs_dos = sum(exceso) / first(esperado), .by = c(estacion, desde)) |>
  inner_join(select(durante, estacion, desde, absorbe_1000), by = c("estacion", "desde"))

print(arrange(dos_vecinas, desc(abs_dos)), n = Inf)

dos_vecinas |>
  summarise(n = n(), dos_med = median(abs_dos),
            radio_med = median(absorbe_1000, na.rm = TRUE),
            r = cor(abs_dos, absorbe_1000, use = "complete.obs"))


# 3. ¿Se van de golpe o de a poco? ---------------------------------------
# El v1 decía que irse es instantáneo, pero lo medía con f. Mes a mes del
# cierre contra la misma base previa. Mes truncado de menos de 20 días no
# entra.

meses <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  map_dfr(1:7, function(m) {
    ini <- ev$desde + 30 * (m - 1)
    fin <- min(ev$desde + 30 * m - 1, ev$hasta)
    if (ini > fin) return(tibble())          # seq() con from > to es un error
    dur <- seq(ini, fin, by = "day")
    if (length(dur) < 20) return(tibble())
    estimar(ev, previa(ev), dur) |> mutate(mes = m)
  })
})

# La muestra cambia de mes a mes: un cierre de 60 días tiene dos meses y uno de
# 196 tiene siete. Esta tabla es para mirar, no para concluir.
meses |>
  summarise(eventos = n(), vecinas_med = median(vecinas_pct, na.rm = TRUE),
            absorbe_med = median(absorbe_1000, na.rm = TRUE),
            anillo_med = median(absorbe_anillo, na.rm = TRUE),
            dias_med = median(dias_tramo), .by = mes) |>
  arrange(mes)

# Y la regla de exclusión depende de la ventana, así que el conjunto de vecinas
# puede cambiar entre meses del mismo evento. Cuántos eventos lo cambian.
meses |> summarise(distintos = n_distinct(n_vec), .by = c(estacion, desde)) |> count(distintos)

# Pareado mes 1 contra mes 3 sobre el conjunto fijo de vecinas: las que están y
# no están excluidas en los dos meses. Sin eso los dos números suman sobre
# estaciones distintas.
det_meses <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  map_dfr(c(1, 3), function(m) {
    ini <- ev$desde + 30 * (m - 1)
    fin <- min(ev$desde + 30 * m - 1, ev$hasta)
    if (ini > fin) return(tibble())
    dur <- seq(ini, fin, by = "day")
    if (length(dur) < 20) return(tibble())
    estimar(ev, previa(ev), dur, detalle = TRUE) |> mutate(mes = m)
  })
})

fijas <- det_meses |>
  filter(metros <= 1000, !excluida) |>
  summarise(meses = n_distinct(mes), .by = c(estacion, desde, estacion_id)) |>
  filter(meses == 2)

pareado <- det_meses |>
  semi_join(fijas, by = c("estacion", "desde", "estacion_id")) |>
  summarise(abs_fija = sum(exceso) / first(esperado), vecinas = n(),
            .by = c(estacion, desde, mes)) |>
  pivot_wider(names_from = mes, values_from = c(abs_fija, vecinas), names_sep = "_m") |>
  filter(!is.na(abs_fija_m1), !is.na(abs_fija_m3)) |>
  mutate(cambio = abs_fija_m3 - abs_fija_m1)

# test: el conjunto tiene que haber quedado fijo de verdad
stopifnot(pareado$vecinas_m1 == pareado$vecinas_m3)

print(arrange(pareado, cambio), n = Inf)
pareado |>
  summarise(n = n(), m1 = median(abs_fija_m1), m3 = median(abs_fija_m3),
            cambio_med = median(cambio), bajan = sum(cambio < 0))


# 4. Apalancamiento ------------------------------------------------------
# Cierres chicos pegados a vecinas grandes dan estimaciones inestables: es el
# motivo de agregar en entradas y no promediar cocientes por evento.

map_dfr(seq_len(nrow(terminados)), function(k) {
  ev  <- terminados[k, ]
  m   <- medias(previa(ev), seq(ev$desde, ev$hasta, by = "day"))
  vec <- distancias |> filter(estacion_id == ev$estacion_id, metros <= 1000) |> pull(otra_id)
  tibble(estacion = ev$estacion, desde = ev$desde,
         base = m$pre[m$estacion_id == ev$estacion_id],
         vecinas = sum(m$pre[m$estacion_id %in% vec], na.rm = TRUE))
}) |>
  mutate(apalancamiento = vecinas / base) |>
  arrange(desc(apalancamiento)) |> print(n = Inf)


# 5. ¿Hay una baja general en la serie? ----------------------------------
# Contexto, no corrección: el control local se la lleva. Panel balanceado y
# mediana del total diario, no promedio: con promedio, junio 2024 daba 456k
# porque tuvo cinco domingos y un feriado. Es el diagnóstico 2 del v1.

balanceadas <- serie |>
  mutate(mes = month(fecha)) |>
  distinct(estacion_id, anio = year(fecha), mes) |>
  count(estacion_id, mes) |>
  filter(n == max(n), .by = mes)

serie |>
  mutate(anio = year(fecha), mes = month(fecha)) |>
  semi_join(balanceadas, by = c("estacion_id", "mes")) |>
  summarise(pax = sum(pax), .by = c(anio, mes, fecha)) |>
  summarise(pax = median(pax), .by = c(anio, mes)) |>
  pivot_wider(names_from = anio, values_from = pax) |>
  arrange(mes) |> print(n = Inf)

# Caída de 15 a 20% de 2023 a 2024, y recuperación parcial en 2025: junio va
# de 621k a 761k y mayo de 637k a 709k. No queda plano. La tarifa subió de
# $125 en febrero a $832 en diciembre de 2024:
# https://observatoriociudad.org/informe-sobre-la-evoluci%C3%B3n-de-pasajeros-y-la-tarifa-del-subte-de-la-ciudad-de-buenos-aires-en-la-%C3%BAltima-d%C3%A9cada-2015-2025/


# 6. Los cierres sin terminar --------------------------------------------
# `terminados` pide que el cierre haya cerrado dos días antes del fin de la
# serie, que es lo que necesita la etapa 3. La absorción no lo necesita.
# Cuánto cambia el agregado si entran.

abiertos <- anti_join(largos_ep, terminados, by = c("estacion_id", "desde"))
select(abiertos, linea, estacion, desde, hasta, dias)

durante_todos <- map_dfr(seq_len(nrow(largos_ep)), function(k) {
  ev <- largos_ep[k, ]
  estimar(ev, previa(ev), seq(ev$desde, min(ev$hasta, fin_serie), by = "day"))
})

agregar(durante_todos, NULL)
agregar(durante_todos, sucio)


# Anexo. Qué quedó en el v1 ----------------------------------------------
# scripts/04-absorcion.R está deprecado pero sigue en el repo, porque sus
# diagnósticos 1, 3, 4 y 5 son el expediente del índice estacional por línea,
# que este script ya no usa. En una línea cada uno:
#
#   1. el índice por estación no es confiable. Partiendo los años en mitades,
#      la correlación da mediana 0,69 y un cuarto por debajo de 0,42.
#   3. de marzo a noviembre las seis líneas caen dentro de 3 o 4 puntos; el
#      spread se concentra en enero, julio y diciembre, y en enero llega al 32%.
#   4. enero 2024 se sale de escala por el quiebre tarifario adentro del año.
#   5. el sesgo por evento, que acá no existe porque no hay índice.
#
# El 2 y el 6 siguen vivos, como secciones 5 y 4 de este script.
