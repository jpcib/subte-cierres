# Figuras del post, v2. Reemplaza al 06. Una sección por figura, en el orden del
# borrador, posts/carta-1-borrador.md. Correr desde la raíz del proyecto.
#
# Una idea por figura. Las cifras se recalculan con R/setup.R y se chequean
# contra los logs de salidas/ antes de dibujar: si no coinciden, frena.
# Colores y tema van en la sección 0, para cambiarlos por los del blog de una vez.

source("R/setup.R")

dir_fig <- "figuras"  # no se versiona: a publicar/ van solo las que cita el post
dir.create(dir_fig, recursive = TRUE, showWarnings = FALSE)


# 0. Tema, colores y nombres ---------------------------------------------
# Material de atlas (R/tema_atlas.R); roles y legibilidad, de dataviz. Override
# local de atlas: el % va pegado al número, sin espacio.

source("R/tema_atlas.R")

tinta      <- TINTA
tinta_2    <- TINTA_MEDIA
c_grilla   <- LINEA
c_eje      <- "#BDB7AA"        # derivado de LINEA, más oscuro: líneas de cero. No es token
placa      <- PLACA
enfasis    <- MAR              # la serie de la que habla la figura
enfasis_2  <- BATIMETRIA[3]    # el mismo azul, más claro: una segunda parte
c_banda    <- BATIMETRIA[1]    # incertidumbre y mitad central
referencia <- FRONTERA         # segunda referencia, solo en f01
contexto   <- "#b5b5b5"        # contexto, L* 74
contexto_2 <- "#8a8a8a"        # contexto que hay que leer, L* 57: separado de MAR (L* 36)
c_franja   <- "#EFECE5"        # período de cierre. Derivado de LINEA, no es token
c_franja_2 <- "#E4E0D6"        # período de base. Derivado de LINEA, no es token

fuente <- "Fuente: SBASE, molinetes 2022-2026."
pie    <- \(...) paste(c(..., fuente), collapse = "\n")

# colores de las líneas de subte: el color sigue a la entidad, excepción a atlas
c_lineas <- c(A = "#00aeef", B = "#ee1c25", C = "#0067b1", D = "#00a651", E = "#7b3f98", H = "#ffd200")

# tamaños y disposición, de dataviz; familias, colores y lámina, de atlas
fam_rotulo <- "Archivo Narrow"
tema <- tema_atlas(base_size = 11) +
  theme(plot.title           = element_text(size = rel(1.1)),
        plot.subtitle        = element_text(margin = margin(b = 10)),
        plot.caption         = element_text(size = rel(0.8)),
        axis.title           = element_text(size = rel(0.85)),
        strip.text           = element_text(hjust = 0, face = "bold"),
        legend.position      = "top",
        legend.justification = "left",
        legend.title         = element_blank(),
        legend.text          = element_text(family = fam_rotulo),
        plot.margin          = margin(12, 16, 12, 12))

# override local de atlas: rótulos directos y leyenda en la familia de rótulos,
# no en la serif del texto, que es la que heredan por defecto
update_geom_defaults("text", list(family = fam_rotulo))
update_geom_defaults(ggrepel::GeomTextRepel, list(family = fam_rotulo))

pct  <- scales::label_percent(accuracy = 1, decimal.mark = ",", big.mark = ".")
num  <- scales::label_number(accuracy = 1, big.mark = ".", decimal.mark = ",")
num1 <- scales::label_number(accuracy = 0.1, big.mark = ".", decimal.mark = ",")

# el panel trae los nombres sin tildes
nombres <- c("AGUERO" = "Agüero", "RIO DE JANEIRO" = "Río de Janeiro", "PUEYRREDON" = "Pueyrredón",
             "ENTRE RIOS" = "Entre Ríos", "GENERAL SAN MARTIN" = "Gral. San Martín",
             "FACULTAD DE MEDICINA" = "Facultad de Medicina")
nombre_de <- \(x) unname(coalesce(nombres[x], str_to_title(x)))


# 1. Las corridas que comparten las figuras ------------------------------
# Copias textuales del 05-v2, secciones 1, 2a, 2b y 3.

semanas <- 24

durante <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  estimar(ev, previa(ev), seq(ev$desde, ev$hasta, by = "day"))
})

det_durante <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  estimar(ev, previa(ev), seq(ev$desde, ev$hasta, by = "day"), detalle = TRUE)
})

post <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev  <- terminados[k, ]
  fin <- min(ev$hasta + largo, fin_serie)
  if (fin - ev$hasta < 20) return(tibble())
  estimar(ev, previa(ev), seq(ev$hasta + 1, fin, by = "day"))
})

curva <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev <- terminados[k, ]
  map_dfr(1:semanas, function(w) {
    vent <- seq(ev$hasta + 7 * (w - 1) + 1, ev$hasta + 7 * w, by = "day")
    if (max(vent) > fin_serie) return(tibble())
    estimar(ev, previa(ev), vent) |> mutate(semana = w)
  })
})

placebo <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev  <- terminados[k, ]
  pre <- previa(ev)
  if (min(pre) < ini_serie) return(tibble())
  map_dfr((ceiling(ventana / 7) + 1):52, function(w) {
    vent <- seq(ev$desde - 7 * w, ev$desde - 7 * w + 6, by = "day")
    if (min(vent) < ini_serie) return(tibble())
    estimar(ev, pre, vent) |> mutate(semana = -w)
  })
}) |>
  filter(!sucio, medidos >= 5)

# chequeo contra 04-absorcion-v2.log y 05-reapertura-v2.log
stopifnot(signif(median(durante$vecinas_pct, na.rm = TRUE), 3) == 0.164,
          nrow(post) == 19, signif(median(post$recuperado), 3) == 0.829,
          nrow(placebo) == 543)


# 2. F01. Un cierre en los molinetes -------------------------------------
# Bulnes día por día, contra su día mediano y el corte del 5%. El día mediano
# es `normal` del 03: la mediana de sus pasajeros diarios en todo el panel.

ej <- filter(terminados, estacion == "BULNES")
stopifnot(nrow(ej) == 1)

rango_ej <- seq(ej$desde - 70, ej$hasta + 56, by = "day")
dia_ej <- presencia |>
  filter(estacion_id == ej$estacion_id) |>
  select(fecha, pax, normal) |>
  complete(fecha = rango_ej) |>
  filter(fecha %in% rango_ej)
normal_ej <- unique(na.omit(dia_ej$normal))
stopifnot(length(normal_ej) == 1)

refs_ej <- tibble(nivel = c(normal_ej, 0.05 * normal_ej),
                  nombre = c(paste0("día mediano (", num(normal_ej), ")"),
                             paste0("corte: 5% del día mediano (", num(0.05 * normal_ej), ")"))) |>
  mutate(nombre = fct_inorder(nombre))

f01 <- ggplot(data = dia_ej, mapping = aes(x = fecha, y = pax)) +
  annotate("rect", xmin = ej$desde, xmax = ej$hasta + 1, ymin = -Inf, ymax = Inf, fill = c_franja) +
  annotate("text", x = ej$desde + 4, y = Inf, label = "cerrada",
           hjust = 0, vjust = 1.6, size = 3.2, colour = tinta_2) +
  geom_hline(data = refs_ej, mapping = aes(yintercept = nivel, colour = nombre),
             linewidth = 0.6, linetype = "dashed") +
  geom_line(colour = enfasis, linewidth = 0.6, na.rm = TRUE) +
  scale_colour_manual(values = setNames(c(contexto_2, referencia), levels(refs_ej$nombre))) +
  scale_y_continuous(labels = num, expand = expansion(mult = c(0.02, 0.1))) +
  scale_x_date(date_breaks = "1 month", date_labels = "%m/%y") +
  labs(x = NULL, y = "pasajeros por día",
       title = "Así se ve un cierre en los molinetes",
       subtitle = "Bulnes (D), 2023, día por día.",
       caption = pie("Día mediano: la mediana de los pasajeros diarios de Bulnes entre 2022 y 2026.")) +
  tema +
  theme(legend.position = "bottom")

ggsave(file.path(dir_fig, "f01-un-cierre-en-los-molinetes.png"), f01,
       width = 17, height = 9.5, units = "cm", dpi = 200, bg = placa)


# 3. F02. Los 25 cierres -------------------------------------------------
# Color de la línea de subte; asterisco a los que seguían cerrados.

cierres_25 <- largos_ep |>
  mutate(abierto = hasta >= fin_serie - 2,
         nombre  = paste0(nombre_de(estacion), if_else(abierto, " *", "")),
         nombre  = fct_reorder(nombre, desde, .desc = TRUE))
stopifnot(nrow(cierres_25) == 25, sum(!cierres_25$abierto) == 20)

f02 <- ggplot(data = cierres_25, mapping = aes(y = nombre)) +
  geom_segment(mapping = aes(x = desde, xend = hasta + 1, colour = linea), linewidth = 2.2) +
  scale_colour_manual(values = c_lineas, labels = \(l) paste("Línea", l)) +
  scale_x_date(limits = c(ini_serie, fin_serie + 1), date_breaks = "1 year", date_labels = "%Y",
               expand = expansion(mult = c(0, 0.01))) +
  guides(colour = guide_legend(nrow = 1)) +
  labs(x = NULL, y = NULL,
       title = "Los 25 cierres de una semana o más",
       subtitle = "Encontrados en los molinetes, 2022 a 2026.",
       caption = pie("* Seguía cerrada al final de los datos, en septiembre de 2026.")) +
  tema +
  theme(panel.grid.major.y = element_blank())

ggsave(file.path(dir_fig, "f02-los-25-cierres.png"), f02,
       width = 17, height = 13, units = "cm", dpi = 200, bg = placa)


# 4. Chequeo del corte de línea, sin figura ------------------------------
# Días de línea caída con cortes de 1%, 5% y 10%: bitácora, 2026-12-18.

dias_linea <- read_csv("data/processed/dias_linea.csv", show_col_types = FALSE)
stopifnot(dias_linea |> filter(ratio < 0.05) |> count(linea) |> pull(n) == c(11, 5, 4, 63, 3, 5))

map_dfr(c(0.01, 0.05, 0.10), \(corte) dias_linea |> filter(ratio < corte) |> count(linea) |> mutate(corte = corte)) |>
  pivot_wider(names_from = corte, values_from = n)


# 5. F04 y F04a a F04d. La comparación, cierre por cierre ----------------
# Cada cierre, sus vecinas y el control, semana a semana, sobre su base. Los
# grupos salen de la ventana del cierre, con la exclusión del estimador: copia
# de R/estimador.R, chequeada contra estimar() en cada cierre.

grupos_lab <- c("la estación cerrada", "vecinas (hasta 1 km)", "control (1,5 a 3 km)")

serie_evento <- function(ev) {
  pre <- previa(ev)
  dur <- seq(ev$desde, ev$hasta, by = "day")
  fechas <- c(pre, dur)
  otros  <- largos_ep |>
    filter(estacion_id != ev$estacion_id) |>
    filter(map2_lgl(desde, hasta, \(a, b) any(fechas >= a & fechas <= b)))
  excl <- c(otros$estacion_id,
            distancias |> filter(estacion_id %in% otros$estacion_id, metros <= 1000) |> pull(otra_id))
  d <- distancias |> filter(estacion_id == ev$estacion_id, !otra_id %in% excl)
  grupos <- setNames(list(ev$estacion_id,
                          d$otra_id[d$metros <= 1000],
                          d$otra_id[between(d$metros, 1500, 3000)]), grupos_lab)

  # Q de cada grupo; la cerrada vale 0 solo si la ventana cae en el cierre
  q <- function(vent) {
    m <- medias(pre, vent)
    en_cierre <- any(vent >= ev$desde & vent <= ev$hasta)
    imap_dfr(grupos, function(ids, g) {
      mm <- filter(m, estacion_id %in% ids)
      if (g == grupos_lab[1] && en_cierre) mm <- mutate(mm, x = coalesce(x, 0))
      mm <- filter(mm, !is.na(pre), !is.na(x))
      tibble(grupo = g, q = if (nrow(mm) > 0) sum(mm$x) / sum(mm$pre) else NA_real_)
    })
  }

  chk <- q(dur)
  esperado <- durante$vecinas_pct[durante$estacion == ev$estacion & durante$desde == ev$desde]
  stopifnot(isTRUE(all.equal(chk$q[2] / chk$q[3] - 1, esperado)) || (is.na(esperado) && is.na(chk$q[2])))

  inicios <- seq(ev$desde - 7 * 12, ev$hasta + 7 * 12, by = "week")
  inicios <- inicios[inicios >= ini_serie & inicios + 6 <= fin_serie]
  map_dfr(seq_along(inicios), function(i) {
    q(seq(inicios[i], inicios[i] + 6, by = "day")) |>
      mutate(fecha = inicios[i] + 3, rel = as.numeric(inicios[i] + 3 - ev$desde) / 7)
  }) |>
    mutate(estacion = ev$estacion, linea = ev$linea, desde = ev$desde, dias = ev$dias,
           grupo = factor(grupo, grupos_lab))
}

col_grupos <- setNames(c(contexto, enfasis, contexto_2), grupos_lab)

# F04: Bulnes, el ejemplo del texto
serie_ej <- serie_evento(ej)
pre_ej   <- previa(ej)

f04 <- ggplot(data = serie_ej, mapping = aes(x = fecha, y = q, colour = grupo)) +
  annotate("rect", xmin = min(pre_ej), xmax = max(pre_ej) + 1, ymin = -Inf, ymax = Inf, fill = c_franja_2) +
  annotate("rect", xmin = ej$desde, xmax = ej$hasta + 1, ymin = -Inf, ymax = Inf, fill = c_franja) +
  annotate("text", x = min(pre_ej) + 14, y = Inf, label = "base", vjust = 1.6, size = 3, colour = tinta_2) +
  annotate("text", x = ej$desde + (ej$hasta - ej$desde) / 2, y = Inf, label = "cierre",
           vjust = 1.6, size = 3, colour = tinta_2) +
  geom_hline(yintercept = 1, colour = c_eje, linewidth = 0.5) +
  geom_line(linewidth = 0.7, na.rm = TRUE) +
  scale_colour_manual(values = col_grupos) +
  scale_y_continuous(labels = pct, limits = c(0, NA)) +
  scale_x_date(date_breaks = "1 month", date_labels = "%m/%y") +
  labs(x = NULL, y = "pasajeros sobre la base",
       title = "Cómo se mide: las vecinas contra el control",
       subtitle = "Bulnes (D), 2023, semana a semana. Base: los 28 días previos al cierre.",
       caption = pie()) +
  tema

ggsave(file.path(dir_fig, "f04-comparacion-bulnes.png"), f04,
       width = 17, height = 10, units = "cm", dpi = 200, bg = placa)

# F04a a F04c: los 19 cierres medidos, de a 6 y el resto en la última (6, 6, 7)
medidos_ev <- semi_join(terminados, durante, by = c("estacion", "desde")) |> arrange(desde)
stopifnot(nrow(medidos_ev) == 19)
series_ev <- map_dfr(seq_len(nrow(medidos_ev)), \(k) serie_evento(medidos_ev[k, ])) |>
  mutate(panel = paste0(nombre_de(estacion), " (", linea, "), ", year(desde)),
         panel = fct_reorder(panel, desde))

franjas_ev <- distinct(series_ev, panel, desde, dias) |>
  mutate(base_ini = -ventana / 7, cierre_fin = dias / 7)

n_ev <- nlevels(series_ev$panel)
# notas al pie por la cantidad: los 6 de los 25 que faltan, y los sin vecinas
no_medido <- anti_join(terminados, medidos_ev, by = c("estacion", "desde"))
stopifnot(no_medido$estacion == "FACULTAD DE MEDICINA")
nota_19 <- sprintf(paste("%d de los %d cierres. Faltan los %d que siguen abiertos y Facultad de Medicina,",
                         "cuya base cae en el cierre de toda la línea D.", sep = "\n"),
                   nrow(medidos_ev), nrow(cierres_25), sum(cierres_25$abierto))

paginas <- split(levels(series_ev$panel), pmin(ceiling(seq_len(n_ev) / 6), n_ev %/% 6))
stopifnot(identical(unname(lengths(paginas)), c(6L, 6L, 7L)))

walk(seq_along(paginas), function(p) {
  s <- filter(series_ev, panel %in% paginas[[p]])
  f <- filter(franjas_ev, panel %in% paginas[[p]])
  sin_vec <- s |>
    summarise(hay = any(grupo == grupos_lab[2] & !is.na(q)), .by = panel) |>
    filter(!hay) |>
    pull(panel)
  nota <- c(if (p == 1) nota_19,
            if (length(sin_vec) > 0) paste0(str_remove(sin_vec, " \\(.*"), ": sin vecinas, todas caen cerca de otro cierre."))
  nota <- if (length(nota) > 0) paste(nota, collapse = "\n")
  g <- ggplot(data = s, mapping = aes(x = rel, y = q, colour = grupo)) +
    geom_rect(data = f, mapping = aes(xmin = base_ini, xmax = 0, ymin = -Inf, ymax = Inf),
              inherit.aes = FALSE, fill = c_franja_2) +
    geom_rect(data = f, mapping = aes(xmin = 0, xmax = cierre_fin, ymin = -Inf, ymax = Inf),
              inherit.aes = FALSE, fill = c_franja) +
    geom_hline(yintercept = 1, colour = c_eje, linewidth = 0.4) +
    geom_line(linewidth = 0.5, na.rm = TRUE) +
    facet_wrap(vars(panel), ncol = 3) +
    scale_colour_manual(values = col_grupos) +
    scale_y_continuous(labels = pct) +
    coord_cartesian(ylim = c(0, 2.2)) +
    labs(x = "semanas desde el cierre", y = "pasajeros sobre la base",
         title = sprintf("Las vecinas contra el control, cierre por cierre (%d de %d)", p, length(paginas)),
         subtitle = "Gris oscuro: la base. Gris claro: el cierre.", caption = pie(nota)) +
    tema
  ggsave(file.path(dir_fig, sprintf("f04%s-comparacion-por-cierre.png", letters[p])), g,
         width = 20, height = 4.8 * ceiling(length(paginas[[p]]) / 3) + 5.2, units = "cm", dpi = 200, bg = placa)
})


# 6. F05. La prueba: semanas sin cierre ----------------------------------

disp <- placebo |>
  select(crudo, recuperado) |>
  pivot_longer(everything(), names_to = "cuenta", values_to = "valor") |>
  mutate(cuenta = factor(cuenta, c("crudo", "recuperado"), c("Sin control", "Con control")))

fuera <- disp |> summarise(fuera = sum(valor < 0.5 | valor > 1.5), .by = cuenta) |> arrange(cuenta)

f05 <- ggplot(data = disp, mapping = aes(x = valor, fill = cuenta)) +
  geom_histogram(binwidth = 0.025, boundary = 1, colour = placa, linewidth = 0.3) +
  geom_vline(xintercept = 1, colour = tinta_2, linewidth = 0.4, linetype = "dashed") +
  facet_wrap(vars(cuenta), ncol = 1) +
  scale_fill_manual(values = c(contexto, enfasis), guide = "none") +
  scale_x_continuous(labels = pct, breaks = seq(0.5, 1.5, 0.25)) +
  coord_cartesian(xlim = c(0.5, 1.5)) +
  labs(x = "pasajeros sobre lo esperado", y = "semanas",
       title = "La prueba: semanas sin cierre",
       subtitle = "Semanas antes de cada cierre. Debería dar 100%.",
       caption = pie(sprintf("Fuera del gráfico: %d semanas sin control y %d con control.",
                             fuera$fuera[1], fuera$fuera[2]))) +
  tema

ggsave(file.path(dir_fig, "f05-prueba-sin-cierre.png"), f05,
       width = 17, height = 11, units = "cm", dpi = 200, bg = placa)


# 7. F06. Las vecinas durante el cierre ----------------------------------

# bitácora, "Vecinas que no suben"
nota_gsm <- "* Gral. San Martín: es temporada, ver F06b."

vec_ev <- durante |>
  filter(!is.na(vecinas_pct)) |>
  mutate(nombre = paste0(nombre_de(estacion), if_else(estacion == "GENERAL SAN MARTIN", " *", "")),
         nombre = fct_reorder(nombre, vecinas_pct))
med_vec <- median(vec_ev$vecinas_pct)
sin_vec_ev <- filter(durante, is.na(vecinas_pct))
stopifnot(nrow(vec_ev) == 18, sin_vec_ev$estacion == "LORIA")
nota_loria <- "Falta Loria: todas sus vecinas caen cerca de otro cierre."

f06 <- ggplot(data = vec_ev, mapping = aes(x = vecinas_pct, y = nombre)) +
  geom_vline(xintercept = 0, colour = c_eje, linewidth = 0.5) +
  geom_vline(xintercept = med_vec, colour = tinta_2, linewidth = 0.4, linetype = "dashed") +
  geom_point(shape = 21, size = 2.6, fill = enfasis, colour = placa, stroke = 0.6) +
  scale_x_continuous(labels = pct) +
  labs(x = "pasajeros de más en las vecinas", y = NULL,
       title = "Las vecinas durante el cierre",
       subtitle = sprintf("Estaciones a menos de 1 km. Punteada: la mediana, %s.", pct(med_vec)),
       caption = pie(nota_gsm, nota_loria)) +
  tema +
  theme(panel.grid.major.y = element_blank())

ggsave(file.path(dir_fig, "f06-vecinas-por-cierre.png"), f06,
       width = 17, height = 11, units = "cm", dpi = 200, bg = placa)


# 7b. F06b. Las vecinas que no suben, un año antes -----------------------
# Copia textual del 04-v2, sección 1b.

cortes <- read_csv("data/processed/dias_linea.csv", show_col_types = FALSE) |>
  filter(ratio < 0.05) |>
  arrange(linea, fecha) |>
  mutate(tramo = cumsum(c(1, diff(fecha) != 1)), .by = linea) |>
  summarise(desde = min(fecha), hasta = max(fecha), dias = n(), .by = c(linea, tramo)) |>
  filter(dias >= 7)
stopifnot("apareció otro corte de línea" = nrow(cortes) == 1, cortes$linea == "D")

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

inesperados <- filter(durante, vecinas_pct < 0.05)
stopifnot("cambió la lista de cierres con vecinas que no suben" =
            setequal(inesperados$estacion, c("GENERAL SAN MARTIN", "PASTEUR", "PUEYRREDON", "URUGUAY")))

vecinas_de <- function(ev) {
  estimar(ev, previa(ev), seq(ev$desde, ev$hasta, by = "day"), detalle = TRUE) |>
    filter(metros <= 1000, !excluida) |>
    select(estacion_id, esperado_est, exceso)
}
anio_antes <- map_dfr(seq_len(nrow(inesperados)), function(k) {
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
})

# chequeo contra 04-absorcion-v2.log, sección 1b
orden_06b <- c("GENERAL SAN MARTIN", "PASTEUR", "PUEYRREDON", "URUGUAY")
anio_antes <- arrange(anio_antes, match(estacion, orden_06b))
stopifnot(identical(anio_antes$ref, c(364, 364, 728, NA)),
          signif(anio_antes$ahora[1:3], 3) == c(-0.112, -0.00215, 0.000998),
          signif(anio_antes$antes[1:3], 3) == c(-0.117, -0.0122, -0.0803),
          anio_antes$n_comun[1:3] == anio_antes$n_vec[1:3])  # mismas vecinas: ahora es vecinas_pct

puntos_06b <- anio_antes |>
  mutate(nombre = factor(nombre_de(estacion), levels = rev(nombre_de(orden_06b)))) |>
  select(nombre, `un año antes, sin cierre` = antes, `con el cierre` = vecinas_pct) |>
  pivot_longer(-nombre, names_to = "momento", values_to = "vecinas") |>
  mutate(momento = factor(momento, levels = c("un año antes, sin cierre", "con el cierre")))
tramos_06b <- anio_antes |>
  mutate(nombre = factor(nombre_de(estacion), levels = levels(puntos_06b$nombre)),
         rotulo = if_else(is.na(dif), "sin año limpio para comparar",
                          paste0(if_else(dif > 0, "+", ""), num1(100 * dif), " puntos")))
x_rotulo <- 0.045  # a la derecha de Uruguay, que está en 2,6%

f06b <- ggplot(mapping = aes(y = nombre)) +
  geom_vline(xintercept = 0, colour = c_eje, linewidth = 0.5) +
  geom_segment(data = filter(tramos_06b, !is.na(antes)),
               aes(x = antes, xend = vecinas_pct), colour = contexto, linewidth = 0.8) +
  geom_point(data = filter(puntos_06b, !is.na(vecinas)), aes(x = vecinas, fill = momento),
             shape = 21, size = 3, colour = placa, stroke = 0.6) +
  geom_text(data = tramos_06b, aes(x = x_rotulo, label = rotulo),
            hjust = 0, size = 3.2, colour = tinta_2) +
  scale_fill_manual(values = c("un año antes, sin cierre" = contexto_2, "con el cierre" = enfasis)) +
  scale_x_continuous(labels = pct, breaks = seq(-0.12, 0, by = 0.04),
                     expand = expansion(mult = c(0.05, 0))) +
  coord_cartesian(xlim = c(-0.13, 0.12), clip = "off") +
  labs(x = "pasajeros de más en las vecinas", y = NULL,
       title = "Las vecinas que no suben, un año antes",
       subtitle = "Las mismas vecinas a menos de 1 km, en las mismas fechas de un año sin cierres cerca.",
       caption = pie("Los cuatro cierres con las vecinas por debajo del 5%.")) +
  tema +
  theme(panel.grid.major.y = element_blank())

ggsave(file.path(dir_fig, "f06b-vecinas-un-anio-antes.png"), f06b,
       width = 17, height = 8, units = "cm", dpi = 200, bg = placa)


# 8. F07, F07a y F07b. Hasta dónde llega ---------------------------------
# Copia del 05-v2, sección 2a, perfil_radio(excluida): el acumulado por radio,
# por cierre, sobre los 11 con dato en todas las bandas. F07a: cada franja por
# separado. F07b: el acumulado de cada cierre.

bandas_dist <- c(0, 400, 700, 1000, 1250, 1500)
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

absorcion_banda <- det_durante |>
  filter(!excluida) |>
  mutate(banda = cut(metros, bandas_dist)) |>
  summarise(abs_banda = sum(exceso) / first(esperado), .by = c(estacion, desde, banda))

acum_ev <- grilla |>
  left_join(absorcion_banda, by = c("estacion", "desde", "banda")) |>
  mutate(abs_banda = case_when(!is.na(abs_banda) ~ abs_banda, is.na(hay) ~ 0, .default = NA_real_)) |>
  arrange(estacion, desde, banda) |>
  mutate(acum = cumsum(abs_banda), .by = c(estacion, desde)) |>
  filter(all(!is.na(abs_banda)), .by = c(estacion, desde)) |>
  mutate(radio = bandas_dist[-1][as.integer(banda)])

acum_radio <- acum_ev |>
  summarise(n = n(), med = median(acum), banda_med = median(abs_banda),
            p25 = quantile(acum, .25), p75 = quantile(acum, .75), .by = c(banda, radio)) |>
  arrange(banda)
stopifnot(acum_radio$n == 11,
          signif(acum_radio$med, 3) == c(0, 0.08, 0.359, 0.336, 0.352),
          signif(acum_radio$banda_med, 3) == c(0, 0.08, 0.0836, -0.0533, -0.00691))
acum_radio <- bind_rows(tibble(radio = 0, med = 0, p25 = 0, p75 = 0), acum_radio)
n_acum <- n_distinct(acum_ev$estacion, acum_ev$desde)
nota_11 <- sprintf("%d de los %d cierres: en los otros %d, alguna franja se queda sin estaciones que medir.",
                   n_acum, nrow(medidos_ev), nrow(medidos_ev) - n_acum)

f07 <- ggplot(data = acum_radio, mapping = aes(x = radio, y = med)) +
  geom_vline(xintercept = 1000, colour = tinta_2, linewidth = 0.4, linetype = "dashed") +
  geom_hline(yintercept = 0, colour = c_eje, linewidth = 0.5) +
  geom_ribbon(mapping = aes(ymin = p25, ymax = p75), fill = c_banda) +
  geom_line(colour = enfasis, linewidth = 0.7) +
  geom_point(shape = 21, size = 2.6, fill = enfasis, colour = placa, stroke = 0.6) +
  scale_x_continuous(breaks = bandas_dist, labels = \(x) paste(num(x), "m")) +
  scale_y_continuous(labels = pct) +
  labs(x = "distancia a la estación cerrada", y = "acumulado",
       title = "Hasta dónde va la gente, acumulado",
       subtitle = paste("Cada punto suma todas las estaciones hasta esa distancia.",
                        "Mediana de 11 cierres y mitad central.", sep = "\n"),
       caption = pie(nota_11)) +
  tema

ggsave(file.path(dir_fig, "f07-hasta-donde-va.png"), f07,
       width = 17, height = 9.5, units = "cm", dpi = 200, bg = placa)

pct1 <- scales::label_percent(accuracy = 0.1, decimal.mark = ",")
franja_lab <- \(b) paste(num(head(bandas_dist, -1)), "a", num(bandas_dist[-1]))[as.integer(b)]

por_franja <- acum_ev |> mutate(franja = factor(franja_lab(banda), franja_lab(1:5)))
med_franja <- acum_radio |>
  filter(radio > 0) |>
  mutate(franja = factor(franja_lab(banda), franja_lab(1:5)))

f07a <- ggplot(data = por_franja, mapping = aes(x = franja, y = abs_banda)) +
  geom_hline(yintercept = 0, colour = c_eje, linewidth = 0.5) +
  geom_point(position = position_jitter(width = 0.12, height = 0, seed = 2026),
             shape = 21, size = 2.2, fill = contexto, colour = placa, stroke = 0.5) +
  geom_crossbar(data = med_franja, mapping = aes(y = banda_med, ymin = banda_med, ymax = banda_med),
                width = 0.5, colour = enfasis, linewidth = 0.6) +
  geom_text(data = med_franja, mapping = aes(y = banda_med, label = pct1(banda_med)),
            nudge_x = 0.33, hjust = 0, size = 3, colour = tinta) +
  scale_x_discrete(expand = expansion(add = c(0.6, 0.9))) +
  scale_y_continuous(labels = pct) +
  labs(x = "franja de distancia (m)", y = "en esa franja",
       title = "Hasta dónde va la gente, franja por franja",
       subtitle = "Gris: cada uno de los 11 cierres. Azul: la mediana.",
       caption = pie(nota_11)) +
  tema +
  theme(panel.grid.major.x = element_blank())

ggsave(file.path(dir_fig, "f07a-hasta-donde-va-por-franja.png"), f07a,
       width = 17, height = 10, units = "cm", dpi = 200, bg = placa)

acum_lineas <- bind_rows(distinct(acum_ev, estacion, desde) |> mutate(radio = 0, acum = 0),
                         select(acum_ev, estacion, desde, radio, acum)) |>
  mutate(nombre = nombre_de(estacion))

f07b <- ggplot(data = acum_lineas, mapping = aes(x = radio, y = acum)) +
  geom_vline(xintercept = 1000, colour = tinta_2, linewidth = 0.4, linetype = "dashed") +
  geom_hline(yintercept = 0, colour = c_eje, linewidth = 0.5) +
  geom_line(mapping = aes(group = interaction(estacion, desde)), colour = contexto, linewidth = 0.5) +
  geom_line(data = acum_radio, mapping = aes(y = med), colour = enfasis, linewidth = 0.9) +
  ggrepel::geom_text_repel(data = filter(acum_lineas, radio == 1500),
                           mapping = aes(label = nombre), size = 2.7, colour = tinta_2,
                           hjust = 0, nudge_x = 40, direction = "y", segment.colour = c_eje, seed = 2026) +
  scale_x_continuous(breaks = bandas_dist, labels = \(x) paste(num(x), "m"),
                     expand = expansion(mult = c(0.02, 0.2))) +
  scale_y_continuous(labels = pct) +
  labs(x = "distancia a la estación cerrada", y = "acumulado",
       title = "Hasta dónde va la gente, acumulado cierre por cierre",
       subtitle = "Gris: cada uno de los 11 cierres. Azul: la mediana.",
       caption = pie(nota_11)) +
  tema

ggsave(file.path(dir_fig, "f07b-hasta-donde-va-por-cierre.png"), f07b,
       width = 17, height = 11, units = "cm", dpi = 200, bg = placa)


# 9. F08. De cada 100 pasajeros ------------------------------------------
# agregar() del estimador, con la regla de exclusión y sin ella.

agr <- agregar(durante, NULL)
stopifnot(agr$n == 17, signif(agr$vecinas_agr, 3) == 0.351, signif(agr$todas_agr, 3) == 0.561)
fuera_agr <- filter(durante, is.na(absorbe_1000) | is.na(absorbe_anillo))
stopifnot(setequal(fuera_agr$estacion, c("LORIA", "PALERMO")))

partes <- c("aparecen en las vecinas",
            "aparecen en vecinas que también reciben de otro cierre",
            "no aparecen en las vecinas")
cada100 <- tibble(parte = factor(partes, partes),
                  desde = c(0, agr$vecinas_agr, agr$todas_agr),
                  hasta = c(agr$vecinas_agr, agr$todas_agr, 1),
                  texto = c("white", tinta, tinta))

f08 <- ggplot(data = cada100) +
  geom_rect(mapping = aes(xmin = desde, xmax = hasta, ymin = 0, ymax = 1, fill = parte),
            colour = placa, linewidth = 1) +
  geom_text(mapping = aes(x = desde + 0.015, y = 0.5, label = round(100 * (hasta - desde)), colour = texto),
            hjust = 0, size = 4.5, fontface = "bold") +
  scale_fill_manual(values = setNames(c(enfasis, enfasis_2, contexto), partes)) +
  scale_colour_identity() +
  scale_x_continuous(expand = expansion(0)) +
  guides(fill = guide_legend(ncol = 1)) +
  labs(x = NULL, y = NULL,
       title = "De cada 100 pasajeros que perdió la estación",
       subtitle = "Durante el cierre, sumando los 17 cierres medibles.",
       caption = pie("17 de los 19: Loria no tiene vecinas y Palermo no tiene estaciones medibles entre 1 y 1,5 km.")) +
  tema +
  theme(axis.text = element_blank(), panel.grid.major = element_blank())

ggsave(file.path(dir_fig, "f08-de-cada-100.png"), f08,
       width = 17, height = 7.5, units = "cm", dpi = 200, bg = placa)


# 10. F09. El tamaño de las vecinas --------------------------------------
# Copia del 04-v2, sección 4: las vecinas a 1000 m sobre la estación, en la base.

apal <- map_dfr(seq_len(nrow(terminados)), function(k) {
  ev  <- terminados[k, ]
  m   <- medias(previa(ev), seq(ev$desde, ev$hasta, by = "day"))
  vec <- distancias |> filter(estacion_id == ev$estacion_id, metros <= 1000) |> pull(otra_id)
  tibble(estacion = ev$estacion, desde = ev$desde,
         base = m$pre[m$estacion_id == ev$estacion_id],
         vecinas = sum(m$pre[m$estacion_id %in% vec], na.rm = TRUE))
}) |>
  mutate(apalancamiento = vecinas / base) |>
  filter(!is.na(apalancamiento)) |>
  mutate(nombre = fct_reorder(nombre_de(estacion), apalancamiento),
         destacado = estacion == "PIEDRAS")
stopifnot(nrow(apal) == 19, signif(max(apal$apalancamiento), 3) == 24.7)

f09 <- ggplot(data = apal, mapping = aes(x = apalancamiento, y = nombre, fill = destacado)) +
  geom_col(width = 0.6) +
  geom_vline(xintercept = 1, colour = tinta_2, linewidth = 0.4, linetype = "dashed") +
  annotate("text", x = 1.4, y = 1, label = "mismo tamaño", hjust = 0, size = 3, colour = tinta_2) +
  geom_text(data = filter(apal, destacado),
            mapping = aes(label = paste(num1(apalancamiento), "veces")),
            hjust = -0.1, size = 3.2, colour = tinta) +
  scale_fill_manual(values = c(`TRUE` = enfasis, `FALSE` = contexto), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(x = "veces", y = NULL,
       title = "Cuántas veces más grandes son las vecinas",
       subtitle = "Pasajeros de las vecinas a menos de 1 km sobre los de la estación.",
       caption = pie()) +
  tema +
  theme(panel.grid.major.y = element_blank())

ggsave(file.path(dir_fig, "f09-tamano-de-las-vecinas.png"), f09,
       width = 17, height = 11, units = "cm", dpi = 200, bg = placa)


# 11. F10. La vuelta, semana a semana ------------------------------------
# Copia del 05-v2, sección 3: panel balanceado y bootstrap por evento.

completos  <- curva |> count(estacion, desde) |> filter(n == semanas)
balanceada <- semi_join(curva, completos, by = c("estacion", "desde"))

set.seed(2026)
boot <- map_dfr(1:1000, function(i) {
  completos |>
    select(estacion, desde) |>
    slice_sample(prop = 1, replace = TRUE) |>
    inner_join(balanceada, by = c("estacion", "desde"), relationship = "many-to-many") |>
    summarise(rec_med = median(recuperado), .by = semana) |>
    mutate(rep = i)
})

bandas <- boot |>
  summarise(lo = quantile(rec_med, .05), hi = quantile(rec_med, .95), .by = semana) |>
  left_join(summarise(balanceada, rec_med = median(recuperado), .by = semana), by = "semana") |>
  arrange(semana)

stopifnot(nrow(completos) == 17,
          signif(bandas$rec_med[c(1, 12, 24)], 3) == c(0.747, 0.89, 0.955),
          signif(bandas$lo[12], 3) == 0.853, signif(bandas$hi[12], 3) == 0.942)

marcas <- filter(bandas, semana %in% c(1, 12, 24))
sin_24 <- anti_join(medidos_ev, completos, by = c("estacion", "desde"))
nota_17 <- sprintf("%d de los %d cierres: %s no tienen las %d semanas completas después de reabrir.",
                   nrow(completos), nrow(medidos_ev),
                   str_replace(paste(nombre_de(sin_24$estacion), collapse = ", "), ", ([^,]*)$", " y \\1"),
                   semanas)

f10 <- ggplot(data = bandas, mapping = aes(x = semana)) +
  geom_hline(yintercept = 1, colour = tinta_2, linewidth = 0.4, linetype = "dashed") +
  annotate("text", x = 1, y = 1, label = "esperado sin cierre", hjust = 0, vjust = -0.6,
           size = 3, colour = tinta_2) +
  geom_ribbon(mapping = aes(ymin = lo, ymax = hi), fill = c_banda) +
  geom_line(mapping = aes(y = rec_med), colour = enfasis, linewidth = 0.8) +
  geom_point(data = marcas, mapping = aes(y = rec_med),
             shape = 21, size = 2.8, fill = enfasis, colour = placa, stroke = 0.6) +
  geom_text(data = marcas, mapping = aes(y = rec_med, label = pct(rec_med)),
            vjust = 2, size = 3.3, colour = tinta) +
  scale_x_continuous(breaks = c(1, seq(4, semanas, 4))) +
  scale_y_continuous(labels = pct) +
  coord_cartesian(ylim = c(0.6, 1.05)) +
  labs(x = "semanas desde la reapertura", y = "pasajeros sobre lo esperado",
       title = "Cuánto vuelve, semana a semana",
       subtitle = "Mediana de 17 cierres y su banda del 90%.",
       caption = pie(nota_17)) +
  tema

ggsave(file.path(dir_fig, "f10-la-vuelta.png"), f10,
       width = 17, height = 9.5, units = "cm", dpi = 200, bg = placa)


# 12. F11. Las vecinas después de reabrir --------------------------------
# Copia del 05-v2, sección 4. El punto de la izquierda es el cierre entero.

vec_curva <- curva |>
  summarise(med = median(vecinas_pct, na.rm = TRUE),
            p25 = quantile(vecinas_pct, .25, na.rm = TRUE),
            p75 = quantile(vecinas_pct, .75, na.rm = TRUE), .by = semana) |>
  arrange(semana)
stopifnot(signif(vec_curva$med[1:2], 3) == c(0.0802, 0.0672))
n_sem <- curva |> filter(!is.na(vecinas_pct)) |> count(semana)
nota_sem <- sprintf("Entre %d y %d cierres según la semana: los que tienen vecinas medibles y datos esa semana.",
                    min(n_sem$n), max(n_sem$n))

f11 <- ggplot(data = vec_curva, mapping = aes(x = semana, y = med)) +
  geom_hline(yintercept = 0, colour = c_eje, linewidth = 0.5) +
  geom_ribbon(mapping = aes(ymin = p25, ymax = p75), fill = c_banda) +
  geom_line(colour = enfasis, linewidth = 0.7) +
  annotate("point", x = 0, y = med_vec, shape = 21, size = 2.8, fill = contexto_2, colour = placa, stroke = 0.6) +
  annotate("text", x = 0.5, y = med_vec, label = paste("durante el cierre:", pct(med_vec)),
           hjust = 0, size = 3.2, colour = tinta) +
  scale_x_continuous(breaks = c(0, seq(4, semanas, 4)),
                     labels = \(x) if_else(x == 0, "cierre", as.character(x))) +
  scale_y_continuous(labels = pct, breaks = seq(-0.05, 0.15, 0.05)) +
  labs(x = "semanas desde la reapertura", y = "pasajeros de más",
       title = "Las vecinas después de reabrir",
       caption = pie(nota_sem),
       subtitle = "Mediana de los cierres y mitad central.") +
  tema

ggsave(file.path(dir_fig, "f11-vecinas-despues.png"), f11,
       width = 17, height = 9, units = "cm", dpi = 200, bg = placa)


# 13. F12. Largo del cierre y vuelta -------------------------------------
# Copia del 05-v2, sección 6.

stopifnot(signif(cor(post$dias, post$recuperado, method = "spearman"), 3) == 0.0509)

f12 <- ggplot(data = post, mapping = aes(x = dias / 30.4, y = recuperado)) +
  geom_hline(yintercept = 1, colour = tinta_2, linewidth = 0.4, linetype = "dashed") +
  annotate("text", x = 2, y = 1, label = "esperado sin cierre", hjust = 0, vjust = -0.6,
           size = 3, colour = tinta_2) +
  geom_point(shape = 21, size = 2.8, fill = enfasis, colour = placa, stroke = 0.6) +
  scale_x_continuous(breaks = 2:7) +
  scale_y_continuous(labels = pct) +
  labs(x = "meses de cierre", y = "pasajeros sobre lo esperado",
       title = "Los cierres largos no vuelven distinto",
       subtitle = paste("Cada punto, una estación en sus dos meses después de reabrir.",
                        "Si los cierres largos volvieran peor, los puntos bajarían hacia la derecha.", sep = "\n"),
       caption = pie()) +
  tema

ggsave(file.path(dir_fig, "f12-largo-y-vuelta.png"), f12,
       width = 17, height = 9.5, units = "cm", dpi = 200, bg = placa)


# 14. F14, F14a y F14b. Pasajes afectados --------------------------------
# Esperado por día (base × control) y por los días de cierre, con los abiertos.
# F14: los dos juntos. F14a: por día. F14b: el cierre entero. F14c: la F14 con
# los días debajo del nombre.

afectados <- map_dfr(seq_len(nrow(largos_ep)), function(k) {
  ev <- largos_ep[k, ]
  estimar(ev, previa(ev), seq(ev$desde, ev$hasta, by = "day"))
})

# chequeo contra 04-absorcion-v2.log, sección 6
agr_todos <- agregar(afectados, NULL)
stopifnot(nrow(afectados) == 24, !anyNA(afectados$control), agr_todos$n == 21,
          signif(agr_todos$vecinas_agr, 3) == 0.367, signif(agr_todos$todas_agr, 3) == 0.584)

mill  <- \(x) scales::number(x / 1e6, accuracy = 0.01, decimal.mark = ",")
mill1 <- \(x) scales::number(x / 1e6, accuracy = 0.1, decimal.mark = ",")
cien  <- \(x) num(round(x, -2))   # es una estimación: al centenar

afectados <- afectados |>
  mutate(por_dia = base * control,
         total   = por_dia * dias,
         nombre  = paste0(nombre_de(estacion), if_else(hasta >= fin_serie - 2, " *", ""), " (", linea, ")"),
         nombre_dias = fct_reorder(paste0(nombre, ", ", dias, " días"), total),
         nombre      = fct_reorder(nombre, por_dia))

nota_por_dia <- "Por día: lo esperado sin el cierre, según los 28 días previos y las estaciones de control."
nota_dias    <- "Días de cierre: solo los días en que la línea funcionó."
nota_abierta <- "* Seguía cerrada al final de los datos, en septiembre de 2026."
nota_med     <- "Falta Facultad de Medicina: su base cae en el cierre de toda la línea D."

# el número va en la barra, así que el eje x sobra
tema_barras <- tema +
  theme(axis.text.x = element_blank(), panel.grid.major = element_blank())

# un color por variable, el mismo en las tres figuras
c_por_dia <- MAR
c_total   <- FRONTERA

# F14: el nombre al medio y una medida a cada lado, en orden de pasajes por día.
# Cada lado va sobre su propio máximo; `hueco` es la mitad del lugar del nombre.
hueco <- 0.41
pares <- afectados |>
  select(nombre, por_dia, total) |>
  pivot_longer(c(por_dia, total), names_to = "medida", values_to = "pasajes") |>
  mutate(largo_barra = pasajes / max(pasajes), .by = medida) |>
  mutate(lado  = if_else(medida == "por_dia", -1, 1),
         texto = if_else(medida == "total", mill(pasajes), cien(pasajes)))

f14 <- ggplot(data = pares, mapping = aes(y = nombre)) +
  geom_tile(mapping = aes(x = lado * (hueco + largo_barra / 2), width = largo_barra, fill = medida),
            height = 0.65) +
  geom_text(mapping = aes(x = lado * (hueco + largo_barra + 0.02), label = texto, hjust = (1 - lado) / 2),
            size = 3, colour = tinta) +
  geom_text(data = afectados, mapping = aes(x = 0, label = nombre_dias), size = 3.1, colour = tinta_2) +
  annotate("text", x = c(-hueco, hueco), y = nrow(afectados) + 1.2, hjust = c(1, 0),
           label = c("por día", "en todo el cierre, en millones"),
           size = 3.4, fontface = "bold", colour = tinta_2) +
  scale_fill_manual(values = c(por_dia = c_por_dia, total = c_total), guide = "none") +
  scale_x_continuous(limits = c(-1, 1) * (hueco + 1.22), expand = expansion(0)) +
  scale_y_discrete(expand = expansion(add = c(0.6, 2))) +   # arriba, lugar para los títulos
  labs(x = NULL, y = NULL,
       title = "Cuántos pasajes afectó cada cierre",
       subtitle = sprintf("Pasajes por día y por todos los días de cierre. Suman %s millones.",
                          mill1(sum(afectados$total))),
       caption = pie(nota_por_dia, paste(nota_dias, "Cada lado tiene su propia escala."),
                     nota_abierta, nota_med)) +
  tema_barras +
  theme(axis.text.y = element_blank())

ggsave(file.path(dir_fig, "f14-pasajes-afectados.png"), f14,
       width = 17, height = 17, units = "cm", dpi = 200, bg = placa)

# F14c: la F14 con los días en un segundo renglón, los dos centrados en la barra.
# El nombre solo es más corto: menos hueco al medio y más alto por fila.
hueco_c <- 0.27

f14c <- ggplot(data = pares, mapping = aes(y = nombre)) +
  geom_tile(mapping = aes(x = lado * (hueco_c + largo_barra / 2), width = largo_barra, fill = medida),
            height = 0.5) +
  geom_text(mapping = aes(x = lado * (hueco_c + largo_barra + 0.02), label = texto, hjust = (1 - lado) / 2),
            size = 3, colour = tinta) +
  geom_text(data = afectados, mapping = aes(x = 0, label = nombre),
            nudge_y = 0.21, size = 3.2, colour = tinta) +
  geom_text(data = afectados, mapping = aes(x = 0, label = paste(dias, "días")),
            nudge_y = -0.21, size = 2.8, colour = tinta_2) +
  annotate("text", x = c(-hueco_c, hueco_c), y = nrow(afectados) + 1, hjust = c(1, 0),
           label = c("por día", "en todo el cierre, en millones"),
           size = 3.4, fontface = "bold", colour = tinta_2) +
  scale_fill_manual(values = c(por_dia = c_por_dia, total = c_total), guide = "none") +
  scale_x_continuous(limits = c(-1, 1) * (hueco_c + 1.22), expand = expansion(0)) +
  scale_y_discrete(expand = expansion(add = c(0.6, 2))) +   # arriba, lugar para los títulos
  labs(x = NULL, y = NULL,
       title = "Cuántos pasajes afectó cada cierre",
       subtitle = sprintf("Pasajes por día y por todos los días de cierre. Suman %s millones.",
                          mill1(sum(afectados$total))),
       caption = pie(nota_por_dia, paste(nota_dias, "Cada lado tiene su propia escala."),
                     nota_abierta, nota_med)) +
  tema_barras +
  theme(axis.text.y = element_blank())

ggsave(file.path(dir_fig, "f14c-pasajes-afectados-dos-renglones.png"), f14c,
       width = 17, height = 24.5, units = "cm", dpi = 200, bg = placa)

f14a <- ggplot(data = afectados, mapping = aes(x = por_dia, y = nombre)) +
  geom_col(width = 0.65, fill = c_por_dia) +
  geom_text(mapping = aes(label = cien(por_dia)), hjust = -0.15, size = 3, colour = tinta) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = NULL, y = NULL,
       title = "Pasajes por día de las estaciones que cerraron",
       subtitle = "Los que habría tenido cada una durante su cierre, de seguir abierta.",
       caption = pie(nota_por_dia, nota_abierta, nota_med)) +
  tema_barras

ggsave(file.path(dir_fig, "f14a-pasajes-por-dia.png"), f14a,
       width = 17, height = 16, units = "cm", dpi = 200, bg = placa)

f14b <- ggplot(data = afectados, mapping = aes(x = total, y = nombre_dias)) +
  geom_col(width = 0.65, fill = c_total) +
  geom_text(mapping = aes(label = mill(total)), hjust = -0.15, size = 3, colour = tinta) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = NULL, y = NULL,
       title = "Pasajes afectados en todo el cierre",
       subtitle = sprintf("En millones: pasajes por día, por los días de cierre. Suman %s.",
                          mill1(sum(afectados$total))),
       caption = pie(nota_por_dia, nota_dias, nota_abierta, nota_med)) +
  tema_barras

ggsave(file.path(dir_fig, "f14b-pasajes-en-todo-el-cierre.png"), f14b,
       width = 17, height = 16.5, units = "cm", dpi = 200, bg = placa)
