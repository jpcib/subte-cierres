# Test de consistencia entre scripts/04-absorcion-v2.R y scripts/05-reapertura-v2.R.
#
#   Rscript tests/test-consistencia.R      desde la raíz del proyecto
#
# Los dos scripts miden la absorción durante el cierre por separado, a propósito:
# el perfil por radio es código textual idéntico en los dos y no una función
# compartida, así la consistencia queda chequeada en vez de supuesta. Esto es el
# chequeo. Si se toca uno y no el otro, frena en la próxima corrida de los dos.
#
# No recalcula nada: compara las cifras de los logs de scripts/salidas/, que es
# lo que los dos scripts dejan commiteado. Compara la secuencia completa de
# números de cada tabla, así que no depende del ancho ni del orden de columnas,
# solo de que las dos tablas tengan la misma forma. Si una cambia de forma, el
# test falla fuerte, que es lo que queremos.

norm <- function(x) trimws(gsub("[[:space:]]+", " ", x))

# Busca la tabla por la firma de sus nombres de columna y devuelve todos los
# números de sus filas. `cual` elige entre repeticiones de la misma firma.
cifras_de <- function(lineas, firma, cual = 1) {
  i <- which(norm(lineas) == firma)
  if (length(i) < cual)
    stop("no encuentro la tabla '", firma, "' (", cual, "a aparicion)", call. = FALSE)
  j <- i[cual] + 1
  # la línea de tipos (<int>, <dbl>) no arranca con un número de fila
  while (j <= length(lineas) && !grepl("^ *[0-9]+ ", lineas[j])) j <- j + 1
  filas <- character()
  while (j <= length(lineas) && grepl("^ *[0-9]+ ", lineas[j])) {
    filas <- c(filas, lineas[j]); j <- j + 1
  }
  if (!length(filas)) stop("la tabla '", firma, "' no tiene filas", call. = FALSE)
  unlist(regmatches(filas, gregexpr("-?[0-9]+\\.?[0-9]*(e[-+]?[0-9]+)?", filas)))
}

log4 <- "scripts/salidas/04-absorcion-v2.log"
log5 <- "scripts/salidas/05-reapertura-v2.log"
for (f in c(log4, log5)) if (!file.exists(f)) stop("falta ", f, ": corré los dos scripts primero")
l4 <- readLines(log4, warn = FALSE)
l5 <- readLines(log5, warn = FALSE)

# firma de columnas, y cuál de las repeticiones en cada log
tablas <- list(
  list("durante, resumen por evento",
       "n con_vecinas vecinas_med absorbe_med todas_med anillo_med", 1, 1),
  # en el 04 esta firma aparece dos veces: la 1a es sobre terminados, como el
  # 05; la 2a es la sección 6, que suma los cierres sin terminar
  list("durante, agregado en entradas",
       "n deficit_agr vecinas_agr todas_agr anillo_agr", 1, 1),
  list("chequeo: detalle suma absorbe_1000",
       "n max_dif", 1, 1),
  list("perfil por radio, exclusion del control",
       "banda con_dato sin_estacion banda_med banda_agr acum_med con_acum acum_agr", 1, 1),
  list("perfil por radio, sin balancear",
       "banda con_dato sin_estacion banda_med banda_agr acum_med con_acum acum_agr", 2, 2),
  list("perfil por radio, regla vieja",
       "banda con_dato sin_estacion banda_med banda_agr acum_med con_acum acum_agr", 3, 3)
)

cat("consistencia 04-absorcion-v2 contra 05-reapertura-v2\n\n")
fallos <- 0
for (t in tablas) {
  a <- cifras_de(l4, t[[2]], t[[3]])
  b <- cifras_de(l5, t[[2]], t[[4]])
  bien <- identical(a, b)
  if (!bien) fallos <- fallos + 1
  cat(if (bien) "  ok    " else "  FALLA ", t[[1]], " (", length(a), " cifras)\n", sep = "")
  if (!bien) {
    cat("          04: ", paste(a, collapse = " "), "\n", sep = "")
    cat("          05: ", paste(b, collapse = " "), "\n", sep = "")
  }
}

cat("\n", if (fallos == 0) "los dos scripts dicen lo mismo\n" else
    paste0(fallos, " tabla(s) no coinciden: los scripts se separaron\n"), sep = "")
quit(status = if (fallos == 0) 0 else 1)
