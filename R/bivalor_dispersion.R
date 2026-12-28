#' Relación entre dos indicadores
#'
#' Diagrama de dispersión con una región por punto, en la unidad original de
#' cada indicador.
#'
#' @inheritParams parametros
#' @param ind_x,ind_y Indicadores de los ejes, por código, número o nombre.
#' @param paleta Con `"incorer"` y `"mono"` se usa un solo color y cada punto
#'   lleva el nombre de la región. Las demás asignan un color a cada una.
#' @param color_mono Color de la paleta `"mono"`.
#' @param modo `"resaltar"` destaca las regiones de `highlight_regiones` y deja
#'   las demás en gris.
#' @param highlight_regiones Regiones que se destacan, por código, nombre o
#'   grupo. Si se indican, no hace falta cambiar `modo`.
#' @param highlight_color Color de las regiones destacadas.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' bivalor_dispersion(2025, "INF1", "SAL1")
#' bivalor_dispersion(2025, "INF1", "SAL1",
#'                    highlight_regiones = c("Loreto", "Puno"))
#' }
#' @export
bivalor_dispersion <- function(edicion = NULL,
                               ind_x,
                               ind_y,
                               regiones = "ALL",
                               usar_codigos = TRUE,
                               incluir_peru = FALSE,
                               paleta = c("incorer", "ipe", "okabe_ito",
                                          "viridis", "mono"),
                               color_mono = "#7486EE",
                               modo = c("normal", "resaltar"),
                               highlight_regiones = character(0),
                               highlight_color = "#A0134F",
                               mostrar_leyenda = TRUE) {
  if (missing(ind_x)) ind_x <- NULL
  if (missing(ind_y)) ind_y <- NULL
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, c(.paletas_discretas, "mono"))
  modo <- .elegir(modo, c("normal", "resaltar"))
  par <- .par_indicadores(edicion, ind_x, ind_y, regiones, usar_codigos,
                          incluir_peru)
  en_x <- par$datos[par$datos$ind_cod == par$x, ]
  en_y <- par$datos[par$datos$ind_cod == par$y, ]
  df <- tibble::tibble(region = en_x$region, x = en_x$valor,
                       y = en_y$valor[match(en_x$region, en_y$region)])
  df <- df[stats::complete.cases(df), ]
  if (!nrow(df)) {
    stop("Ninguna región tiene datos en los dos indicadores.", call. = FALSE)
  }

  resaltadas <- .resaltadas(highlight_regiones, df$region, usar_codigos)
  if (modo == "resaltar" && !length(resaltadas)) {
    stop("Indica en `highlight_regiones` qué regiones se destacan.",
         call. = FALSE)
  }
  un_color <- length(resaltadas) || paleta %in% c("incorer", "mono")
  df$frente <- if (length(resaltadas)) df$region %in% resaltadas else TRUE

  p <- ggplot2::ggplot(df, ggplot2::aes(.data$x, .data$y))
  if (un_color) {
    color <- if (length(resaltadas)) {
      highlight_color
    } else if (paleta == "mono") {
      color_mono
    } else {
      .color[["azul"]]
    }
    p <- p +
      ggplot2::geom_point(data = df[!df$frente, ], size = 3,
                          colour = .color[["tenue"]]) +
      ggplot2::geom_point(data = df[df$frente, ], size = 3.8, shape = 21,
                          fill = color, colour = "white", stroke = 0.8) +
      .g_repel(
        data = df[df$frente, ], ggplot2::aes(label = .data$region),
        size = 3.2, seed = 4, colour = .color[["tinta"]], bg.colour = "white",
        bg.r = 0.12, box.padding = 0.35, point.padding = 0.15,
        min.segment.length = 0.3, segment.size = 0.3,
        segment.colour = .color[["gris"]], max.overlaps = Inf,
        max.time = 2, max.iter = 20000
      )
  } else {
    niveles <- sort(unique(df$region))
    p <- p +
      ggplot2::geom_point(ggplot2::aes(colour = .data$region), size = 3) +
      ggplot2::scale_colour_manual(
        values = stats::setNames(.colores_discretos(length(niveles), paleta),
                                 niveles),
        name = NULL, guide = if (isTRUE(mostrar_leyenda)) "legend" else "none"
      )
  }
  nombres <- .nombre_indicador(c(par$x, par$y))
  eje <- function(i, d) {
    .cortar(paste0(nombres[i], " (", .minuscula(.unidad_corta(.unidad_de(d))),
                   ")"), 70)
  }
  p +
    ggplot2::scale_x_continuous(labels = .marca_eje) +
    ggplot2::scale_y_continuous(labels = .marca_eje) +
    ggplot2::labs(
      title = .cortar(paste(nombres[1], "y", .minuscula(nombres[2])), 60),
      subtitle = paste0("Un punto por región, INCORE ", edicion),
      x = eje(1, en_x), y = eje(2, en_y), caption = .nota_fuente(par$datos)
    ) +
    tema_incore()
}
