# Chequeo aparte del 05-reapertura-v2: desglose por evento de la absorción en
# entradas en las semanas 1 y 2 después de la reapertura. Es el de la tabla de
# Uruguay en notas/bitacora-v2.md, "Revisión externa del v2", resultados.
#
# Copia del scratchpad (sem12.R). Lo único que cambia es el setup: allá
# cargaba un recorte del v2 hecho con sed; acá lee el v2 y evalúa las mismas
# líneas, de la primera hasta `nrow(terminados)`. Correr desde la raíz del
# proyecto.

v2 <- readLines("scripts/05-reapertura-v2.R")
suppressMessages(eval(parse(text = v2[1:grep("^nrow\\(terminados\\)", v2)])))

options(width = 200, tibble.width = Inf)
s12 <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  map_dfr(1:2, \(w) estimar(ev, previa(ev), seq(ev$hasta + 7 * (w - 1) + 1, ev$hasta + 7 * w, by = "day")) |> mutate(semana = w))
}) |> mutate(esperado = base * control, faltan = esperado - nivel,
             vec_pax = absorbe_1000 * esperado, todas_pax = absorbe_todas * esperado, an_pax = absorbe_anillo * esperado)
s12 |> filter(semana == 1) |> select(estacion, esperado, faltan, n_vec, n_vec_todas, vec_pax, todas_pax, an_pax, vecinas_pct) |>
  arrange(desc(abs(todas_pax))) |> print(n = Inf)
cat("\nagregado por semana: todos los eventos con cuenta vieja, vs sin Uruguay/Loria\n")
s12 |> summarise(n = n(), faltan = sum(faltan), todas = sum(todas_pax), share_todas = sum(todas_pax) / sum(faltan), .by = semana) |> print()
s12 |> filter(!estacion %in% c("URUGUAY", "LORIA")) |>
  summarise(n = n(), share_todas = sum(todas_pax) / sum(faltan), share_nueva = sum(vec_pax, na.rm = TRUE) / sum(faltan),
            share_anillo = sum(an_pax, na.rm = TRUE) / sum(faltan), .by = semana) |> print()
