# Test de R/estimador.R. Fija los invariantes del estimador contra los valores
# del log commiteado, para que un refactor que cambie comportamiento frene acá
# y no en una tabla del post tres semanas después.
#
#   Rscript tests/test-estimador.R     desde la raíz del proyecto
#
# No corre el placebo ni la curva: tarda demasiado para un test. Esos quedan
# como validación adentro del 05-v2. Acá van unos pocos eventos reales y las
# tres reglas que más duelen si se rompen en silencio.
#
# El setup sale del 05-v2 hasta nrow(terminados), igual que el chequeo de
# semanas 1 y 2: así el estimador se prueba en el mismo entorno en que corre.

v2 <- readLines("scripts/05-reapertura-v2.R")
suppressMessages(eval(parse(text = v2[1:grep("^nrow\\(terminados\\)", v2)])))

fallos <- 0
ok <- function(etiqueta, cond) {
  bien <- isTRUE(cond)
  cat(if (bien) "  ok    " else "  FALLA ", etiqueta, "\n", sep = "")
  if (!bien) fallos <<- fallos + 1
}

# 1. Valores de la ventana de 60 días, contra salidas/05-reapertura-v2.log ----
# Tres eventos: uno limpio chico, uno limpio con control grande, y Uruguay,
# que se queda sin vecinas usables y tiene que devolver NA y no cero.

post_de <- function(e) {
  ev  <- filter(terminados, estacion == e)
  fin <- min(ev$hasta + largo, fin_serie)
  estimar(ev, previa(ev), seq(ev$hasta + 1, fin, by = "day"))
}

cb <- post_de("CASTRO BARROS")
ok("Castro Barros crudo 0,793",       signif(cb$crudo, 3) == 0.793)
ok("Castro Barros recuperado 0,761",  signif(cb$recuperado, 3) == 0.761)
ok("Castro Barros n_lejos 18",        cb$n_lejos == 18)
ok("Castro Barros n_vec 2",           cb$n_vec == 2)
ok("Castro Barros limpio",            cb$sucio == FALSE)

ju <- post_de("JUJUY")
ok("Jujuy recuperado 0,798",          signif(ju$recuperado, 3) == 0.798)
ok("Jujuy n_lejos 30",                ju$n_lejos == 30)
ok("Jujuy n_vec 5",                   ju$n_vec == 5)

ur <- post_de("URUGUAY")
ok("Uruguay recuperado 1,06",         signif(ur$recuperado, 3) == 1.06)
ok("Uruguay sin vecinas usables",     ur$n_vec == 0 && ur$n_vec_todas == 9)
ok("Uruguay vecinas_pct NA, no 0",    is.na(ur$vecinas_pct))
ok("Uruguay sucio",                   ur$sucio == TRUE)

# 2. La regla de exclusión ---------------------------------------------------
# Una estación cerca de un cierre ajeno está absorbiendo: su exceso es positivo
# si el cierre ajeno cae en la ventana medida y negativo si cae solo en la base.
# Si esto se invierte, la exclusión está sacando lo que no debe.

det <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  estimar(ev, previa(ev), seq(ev$desde, ev$hasta, by = "day"), detalle = TRUE)
})

tipos <- det |>
  filter(excluida, !cerrada) |>
  mutate(tipo = case_when(otro_en_base & otro_en_vent ~ "base y ventana",
                          otro_en_base ~ "solo base",
                          otro_en_vent ~ "solo ventana")) |>
  summarise(pct = sum(exceso) / sum(esperado_est), .by = tipo)
p <- setNames(tipos$pct, tipos$tipo)

ok("solo ventana +0,12",     signif(p[["solo ventana"]], 2) == 0.12)
ok("base y ventana +0,081",  signif(p[["base y ventana"]], 2) == 0.081)
ok("solo base -0,023",       signif(p[["solo base"]], 2) == -0.023)
ok("ventana > base",         p[["solo ventana"]] > p[["solo base"]])

# 3. El detalle y el resumen tienen que dar lo mismo -------------------------
# absorbe_1000 del resumen contra la suma por estación del detalle. Es el
# chequeo que ata las dos salidas del mismo `estimar()`.

durante <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  estimar(ev, previa(ev), seq(ev$desde, ev$hasta, by = "day"))
})

dif <- det |>
  filter(!excluida, metros <= 1000) |>
  summarise(chk = sum(exceso) / first(esperado), .by = c(estacion, desde)) |>
  inner_join(select(durante, estacion, desde, absorbe_1000), by = c("estacion", "desde")) |>
  summarise(max_dif = max(abs(chk - absorbe_1000)))

ok("detalle = resumen",      dif$max_dif == 0)

# 4. Los guardas frenan ------------------------------------------------------

ok("tramo_gap frena fuera de rango", inherits(try(tramo_gap(400), silent = TRUE), "try-error"))
ok("previa da 28 días",              length(previa(terminados[1, ])) == 28)
ok("sin pares a 0 m",                all(distancias$metros > 0))

cat("\n", if (fallos == 0) "todo ok" else paste(fallos, "fallas"), "\n", sep = "")
if (fallos > 0) quit(status = 1)
