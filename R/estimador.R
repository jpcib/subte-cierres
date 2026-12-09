# Estimador de la etapa 3. Lo usan scripts/05-reapertura-v2.R, el chequeo de
# semanas 1 y 2 y tests/test-estimador.R. Vive acá porque tiene tres llamadores
# y porque una copia desincronizada falla en silencio.
#
# No arma su propio entorno: espera los objetos del setup de los scripts.
# `estimador_requiere()` lo chequea y frena temprano si falta alguno.

estimador_requiere <- function() {
  faltan <- setdiff(c("mat", "est_panel", "ini_serie", "fin_serie",
                      "distancias", "largos_ep", "ventana"), ls(globalenv()))
  if (length(faltan)) stop("falta el setup del script: ", paste(faltan, collapse = ", "))
  invisible(TRUE)
}


# Media diaria por estación sobre los días que midió. Por estación y no total
# de red: una estación o una línea que falta unos días no le cambia la cuenta
# a las demás.
media_en <- function(fechas) {
  f <- as.character(fechas[fechas >= ini_serie & fechas <= fin_serie])
  m <- rowMeans(mat[, f, drop = FALSE], na.rm = TRUE)
  replace(m, is.nan(m), NA)
}

medias <- function(pre, vent) tibble(estacion_id = est_panel, pre = media_en(pre), x = media_en(vent))

estimar <- function(ev, pre, vent, detalle = FALSE) {
  m   <- medias(pre, vent)
  own <- filter(m, estacion_id == ev$estacion_id)
  if (nrow(own) == 0 || is.na(own$pre)) return(tibble())
  nivel   <- coalesce(own$x, 0)  # cerrada en la ventana: nivel 0, no NA
  medidos <- sum(!is.na(mat[as.character(ev$estacion_id),
                            as.character(vent[vent >= ini_serie & vent <= fin_serie])]))

  # Otros cierres de 7 días o más con algún día adentro de las ventanas. Ni
  # ellas ni sus vecinas a 1000 m sirven de control: están cerradas o
  # absorbiendo.
  fechas <- c(pre, vent)
  otros  <- largos_ep |>
    filter(estacion_id != ev$estacion_id) |>
    filter(map2_lgl(desde, hasta, \(a, b) any(fechas >= a & fechas <= b)))
  excluidas <- c(otros$estacion_id,
                 distancias |> filter(estacion_id %in% otros$estacion_id, metros <= 1000) |> pull(otra_id))

  d  <- distancias |> filter(estacion_id == ev$estacion_id) |> select(otra_id, metros, misma_linea)
  mm <- m |> filter(!is.na(pre), !is.na(x)) |> inner_join(d, by = c(estacion_id = "otra_id"))

  # control principal: la banda de 1500 a 3000 m. El de la misma línea a más
  # de 1500 m va al lado como chequeo de estacionalidad por línea.
  ctl_lejos <- filter(mm, between(metros, 1500, 3000), !estacion_id %in% excluidas)
  ctl_linea <- filter(mm, misma_linea, metros > 1500, !estacion_id %in% excluidas)
  if (nrow(ctl_lejos) == 0) return(tibble())

  # Vecinas y anillo con la misma exclusión que el control: una vecina que
  # absorbe de otro cierre no le suma a este. Bitácora, "Revisión externa".
  # `vec_todas` es la versión anterior, que solo sacaba a las cerradas, para
  # ver cuánto movía.
  # cada radio se define una vez: el filtro y el NA/0 de exceso() usan el mismo
  r_vec     <- \(m) m <= 1000
  r_anillo  <- \(m) m > 1000 & m < 1500
  vec       <- filter(mm, r_vec(metros), !estacion_id %in% excluidas)
  vec_todas <- filter(mm, r_vec(metros), !estacion_id %in% otros$estacion_id)
  anillo    <- filter(mm, r_anillo(metros), !estacion_id %in% excluidas)

  control     <- sum(ctl_lejos$x) / sum(ctl_lejos$pre)
  control_med <- median(ctl_lejos$x / ctl_lejos$pre)  # robustez: sin peso por volumen
  esperado    <- own$pre * control

  # Con detalle = TRUE, la tabla por estación a menos de 1500 m en vez del
  # resumen: para la absorción por banda de distancia y para testear la regla
  # de exclusión. otro_en_base / otro_en_vent: la estación está cerrada o a
  # 1000 m o menos de un cierre ajeno que cae en la base o en la ventana.
  if (detalle) {
    cerca_de <- function(o) {
      c(o$estacion_id, distancias |> filter(estacion_id %in% o$estacion_id, metros <= 1000) |> pull(otra_id))
    }
    en <- function(f) filter(otros, map2_lgl(desde, hasta, \(a, b) any(f >= a & f <= b)))
    # afuera del mutate: adentro, `pre` es la columna de medias y no las fechas
    en_base <- cerca_de(en(pre))
    en_vent <- cerca_de(en(vent))
    return(mm |>
      filter(metros < 1500) |>
      mutate(estacion = ev$estacion, desde = ev$desde, esperado,
             esperado_est = pre * control,
             exceso       = x - esperado_est,
             cerrada      = estacion_id %in% otros$estacion_id,
             excluida     = estacion_id %in% excluidas,
             otro_en_base = estacion_id %in% en_base,
             otro_en_vent = estacion_id %in% en_vent) |>
      select(estacion, desde, estacion_id, metros, esperado, esperado_est, exceso,
             cerrada, excluida, otro_en_base, otro_en_vent))
  }

  # Sin estaciones en el radio la absorción es cero: no hay dónde entrar. Con
  # estaciones pero todas excluidas no se sabe: NA. Excluidas en parte, la
  # suma de las que quedan es un piso.
  exceso <- function(v, radio) {
    if (nrow(v) > 0) return(sum(v$x - v$pre * control) / esperado)
    if (any(radio(d$metros))) NA_real_ else 0
  }

  tibble(estacion = ev$estacion, linea = ev$linea, desde = ev$desde, hasta = ev$hasta,
         dias = ev$dias, dias_tramo = length(vent), medidos,
         # días entre el centro de la base y el centro de la ventana medida, sin
         # signo: en el placebo la ventana va antes de la base
         gap = abs(as.numeric(mean(vent) - mean(pre))),
         base = own$pre, nivel,
         crudo            = nivel / own$pre,
         control, control_linea = sum(ctl_linea$x) / sum(ctl_linea$pre),
         n_lejos = nrow(ctl_lejos), n_linea = nrow(ctl_linea),
         # peso de la estación más grande del control
         peso_max         = max(ctl_lejos$pre) / sum(ctl_lejos$pre),
         recuperado       = nivel / esperado,
         recuperado_linea = nivel / (own$pre * control_linea),
         recuperado_med   = nivel / (own$pre * control_med),
         # exceso de las vecinas sobre su propio esperado, y el mismo exceso en
         # entradas de la estación cerrada
         n_vec = nrow(vec), n_vec_todas = nrow(vec_todas),
         vecinas_pct      = if (nrow(vec) > 0) sum(vec$x) / (sum(vec$pre) * control) - 1 else NA_real_,
         absorbe_1000     = exceso(vec, r_vec),
         absorbe_todas    = exceso(vec_todas, r_vec),
         absorbe_anillo   = exceso(anillo, r_anillo),
         # otro cierre a menos de 1500 m adentro de alguna ventana
         sucio            = any(d$metros[d$otra_id %in% otros$estacion_id] <= 1500))
}

# Suma en entradas sobre eventos, en vez de mediana de cocientes. La absorción
# por evento está apalancada: una estación chica con vecinas grandes convierte
# 1% de ruido en las vecinas en 20 puntos de la cerrada.
# Solo eventos con vecinas y anillo medibles, así déficit y absorción salen
# del mismo conjunto.
agregar <- function(df, por) {
  df |>
    filter(!is.na(absorbe_1000), !is.na(absorbe_anillo)) |>
    mutate(esperado = base * control) |>
    summarise(n = n(),
              deficit_agr = sum(esperado - nivel) / sum(esperado),
              vecinas_agr = sum(absorbe_1000 * esperado) / sum(esperado),
              todas_agr   = sum(absorbe_todas * esperado) / sum(esperado),
              anillo_agr  = sum(absorbe_anillo * esperado) / sum(esperado),
              .by = {{ por }})
}

previa <- function(ev, v = ventana) seq(ev$desde - v, ev$desde - 1, by = "day")

# los mismos tramos de gap para el placebo y para la curva. Un gap más allá
# del último corte frena en vez de volver NA: con la próxima bajada hay que
# revisar los cortes y si el placebo llega a cubrirlo.
tramo_gap <- function(g) {
  t <- cut(g, c(0, 60, 120, 180, 240, 300, 380))
  stopifnot("gap fuera de los tramos del placebo" = !anyNA(t[!is.na(g)]))
  t
}
