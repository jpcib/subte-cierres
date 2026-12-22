# Copia textual de ~/.claude/skills/graficos-atlas/R/tema_atlas.R, 2026-12-18.
# No se edita acá: los cambios van a la skill y se vuelve a copiar. Los
# overrides de este repo van en el script que lo usa (06-figures-v2, sección 0).

# tema_atlas.R — identidad visual juancib.ar para gráficos en R
# Sistema de diseño: juancib.ar v1. Requiere ggplot2 >= 3.5.0.
# Las figuras son láminas: fondo `placa`, también en el tema Noche.

if (utils::packageVersion("ggplot2") < "3.5.0") {
  stop("tema_atlas() requiere ggplot2 >= 3.5.0 (instalada: ",
       as.character(utils::packageVersion("ggplot2")), ")", call. = FALSE)
}

# ---- Tokens -----------------------------------------------------------------

PLACA       <- "#FBFAF7"  # fondo de lámina
TINTA       <- "#1E2430"  # texto principal, contorno de rellenos
TINTA_MEDIA <- "#475063"  # ejes, bajada
TINTA_SUAVE <- "#626A7A"  # epígrafe, fuente
LINEA       <- "#D8D3C7"  # grilla
MAR         <- "#1F5A7A"  # acento / serie única
FRONTERA    <- "#A8433A"  # anotaciones y marcas de error, con moderación

# Rellenos categóricos. Orden «legibilidad»: las tres primeras son las únicas
# tres simultáneamente distinguibles con daltonismo (ver SKILL.md).
PAISES_LEGIBILIDAD <- c(amarillo = "#F2E3A6", verde = "#CADDB4", lila = "#D8CBE5",
                        rosa     = "#F2C6BA", durazno = "#F4D3AB")
# Orden documentado en el sistema de diseño, para reproducir material existente.
PAISES_ATLAS <- c(rosa = "#F2C6BA", amarillo = "#F2E3A6", verde = "#CADDB4",
                  lila = "#D8CBE5", durazno = "#F4D3AB")
PAISES <- PAISES_ATLAS  # compatibilidad con el README del sistema

# Acentos de datos: trazos, puntos y series. Los países son relleno; esto es tinta.
# `mar` y `frontera` ya son tokens del sistema; los otros tres son derivados en el
# mismo registro (croma 0,08-0,14, el de mar/frontera/cota) y están propuestos,
# no ratificados. Todos >= 4,5:1 sobre placa; peor par con daltonismo dE 18,6.
ACENTOS <- c(mar       = "#1F5A7A",  # token
             frontera  = "#A8433A",  # token
             bosque    = "#334C00",  # propuesto
             altiplano = "#8B5AB2",  # propuesto
             estepa    = "#645400")  # propuesto

# Obsoleto: oscurecer los países sin subir croma da tonos sucios que además
# siguen colisionando (amarillo/durazno dE 3,2). Usa ACENTOS.
PAISES_TRAZO <- ACENTOS[c("estepa", "bosque", "altiplano", "frontera", "mar")]

BATIMETRIA  <- c("#D3E6EC", "#B4CFDB", "#8FB4C6", "#5E8FA9", "#356F8E")
HIPSOMETRIA <- c("#B9D3A2", "#E2E1A6", "#E8CB94", "#CFA77E", "#A57E5E")

# ---- Tipografía -------------------------------------------------------------

.FUENTES <- c(titulos = "Archivo", rotulo = "Archivo Narrow",
              texto = "Source Serif 4", mono = "JetBrains Mono")

.fuente <- function(rol) {
  fam <- unname(.FUENTES[[rol]])
  if (!requireNamespace("systemfonts", quietly = TRUE)) return(fam)
  if (fam %in% systemfonts::system_fonts()$family) return(fam)
  if (!isTRUE(getOption("tema_atlas.aviso_fuentes", FALSE))) {
    warning("Fuentes del sistema de diseno no instaladas (", fam,
            "). Instalalas con sysfonts/showtext o systemfonts::register_font(); ",
            "mientras tanto el tema usa la fuente por defecto.", call. = FALSE)
    options(tema_atlas.aviso_fuentes = TRUE)
  }
  ""
}

# ---- Tema -------------------------------------------------------------------

#' Tema de lámina juancib.ar
#' @param base_size tamano base en pt. Elegilo por el ancho de exportacion,
#'   no por el sistema de diseno: 12 para 6-7in de ancho, 14 a partir de 9in.
tema_atlas <- function(base_size = 12) {
  ggplot2::theme_minimal(base_size = base_size, base_family = .fuente("texto")) +
    ggplot2::theme(
      plot.background     = ggplot2::element_rect(fill = PLACA, colour = NA),
      panel.background    = ggplot2::element_rect(fill = PLACA, colour = NA),
      panel.grid.major    = ggplot2::element_line(colour = LINEA, linewidth = 0.3),
      panel.grid.minor    = ggplot2::element_blank(),
      text                = ggplot2::element_text(colour = TINTA),
      axis.text           = ggplot2::element_text(colour = TINTA_MEDIA,
                                                  family = .fuente("rotulo")),
      axis.title          = ggplot2::element_text(colour = TINTA_MEDIA,
                                                  family = .fuente("rotulo")),
      plot.title          = ggplot2::element_text(family = .fuente("titulos"),
                                                  face = "bold",
                                                  margin = ggplot2::margin(b = 4)),
      plot.subtitle       = ggplot2::element_text(face = "italic",
                                                  colour = TINTA_MEDIA,
                                                  margin = ggplot2::margin(b = 12)),
      plot.caption        = ggplot2::element_text(family = .fuente("rotulo"),
                                                  colour = TINTA_SUAVE, hjust = 0),
      plot.caption.position = "plot",
      plot.title.position = "plot",
      legend.key          = ggplot2::element_rect(fill = PLACA, colour = NA),
      strip.text          = ggplot2::element_text(family = .fuente("rotulo"),
                                                  colour = TINTA_MEDIA)
    )
}

# ---- Escalas categóricas ----------------------------------------------------

.paleta_paises <- function(orden = c("legibilidad", "atlas")) {
  orden <- match.arg(orden)
  if (orden == "atlas") PAISES_ATLAS else PAISES_LEGIBILIDAD
}

.pal_discreta <- function(colores, etiqueta) {
  function(n) {
    if (n > length(colores)) {
      stop(etiqueta, ": hay ", length(colores), " colores y se pidieron ", n,
           ". No se recicla ni se interpola la paleta. Agrupa en <<Otros>>, ",
           "usa facetas o rotula directo.", call. = FALSE)
    }
    if (n > 3) {
      warning(etiqueta, ": ", n, " categorias por color. Solo tres tonos de pais ",
              "son distinguibles con daltonismo (amarillo/durazno colisionan en ",
              "dE 1,4). Agrupa, faceta o rotula directo.", call. = FALSE)
    }
    unname(colores[seq_len(n)])
  }
}

.pal_acentos <- function(etiqueta) {
  function(n) {
    if (n > length(ACENTOS)) {
      stop(etiqueta, ": hay ", length(ACENTOS), " acentos y se pidieron ", n,
           ". No se recicla ni se interpola. Agrupa, faceta o rotula directo.",
           call. = FALSE)
    }
    unname(ACENTOS[seq_len(n)])
  }
}

#' Rellenos categóricos: los países, como un mapa político.
#' Acompanalo con `colour = TINTA, linewidth = 0.4` en la geometria (0,4 mm).
escala_relleno_paises <- function(..., orden = c("legibilidad", "atlas")) {
  ggplot2::discrete_scale(
    aesthetics = "fill",
    palette = .pal_discreta(.paleta_paises(orden), "escala_relleno_paises()"),
    ...
  )
}

#' Trazos, puntos y series categóricas: los acentos de datos.
#' Cinco son distinguibles con daltonismo, a diferencia de los países.
escala_color_acentos <- function(..., aesthetics = "colour") {
  ggplot2::discrete_scale(
    aesthetics = aesthetics,
    palette = .pal_acentos("escala_color_acentos()"),
    ...
  )
}

#' Alias retrocompatible.
escala_color_trazo <- function(...) escala_color_acentos(...)

#' Los países no pintan trazos: 1,2-1,5:1 sobre placa.
escala_color_paises <- function(...) {
  stop("Los colores de pais son rellenos, no trazos: dan 1,2-1,5:1 sobre placa ",
       "y no sostienen una linea ni un punto. Usa escala_color_acentos() ",
       "(acentos de datos: 4,5:1 y separables) o rotula directo.",
       call. = FALSE)
}

# ---- Escalas de magnitud ----------------------------------------------------

#' Magnitud continua. `rampa = "hipsometria"` solo para terreno y altura:
#' su luminancia no es monotona y no sirve para codificar magnitud.
escala_relleno_magnitud <- function(..., rampa = c("batimetria", "hipsometria")) {
  rampa <- match.arg(rampa)
  if (rampa == "hipsometria") {
    warning("hipsometria no es monotona en luminancia (L* 81,6 -> 88,3 -> 82,9 ",
            "-> 71,2 -> 55,8): el paso 2 se lee mas claro que el 1. Usala para ",
            "terreno y altura; para magnitud, batimetria.", call. = FALSE)
  }
  ggplot2::scale_fill_gradientn(
    colours = if (rampa == "batimetria") BATIMETRIA else HIPSOMETRIA, ...
  )
}

#' Divergente: batimetría <-> hipsometría con placa al centro.
escala_relleno_divergente <- function(..., centro = 0) {
  ggplot2::scale_fill_gradientn(
    colours = c(rev(BATIMETRIA), PLACA, HIPSOMETRIA),
    rescaler = function(x, to = c(0, 1), from = range(x, na.rm = TRUE)) {
      scales::rescale_mid(x, to, from, mid = centro)
    },
    ...
  )
}

# ---- Anotación y salida -----------------------------------------------------

#' Anotación en `frontera`, como las fronteras punteadas de los mapas.
anotacion_frontera <- function(geom, ..., colour = FRONTERA) {
  # linewidth/linetype quedan al que llama: annotate() los rechaza en geom="text".
  ggplot2::annotate(geom = geom, ..., colour = colour)
}

#' Guardar una lámina con el fondo correcto.
guardar_lamina <- function(archivo, grafico = ggplot2::last_plot(),
                           ancho = 6.5, alto = 4, dpi = 300) {
  ggplot2::ggsave(archivo, grafico, width = ancho, height = alto,
                  dpi = dpi, bg = PLACA)
}
