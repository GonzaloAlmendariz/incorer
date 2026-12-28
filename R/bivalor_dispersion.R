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
#' @param modo Ya no hace falta: basta con `resaltar`. Con `"resaltar"`, se comprueba
#'   que haya alguna región destacada.
#' @param highlight_regiones Nombre anterior de `resaltar`.
#' @param highlight_color Color de las regiones destacadas.
#' @param mostrar_recta Si es `TRUE`, dibuja la recta de regresión y agrega al
#'   subtítulo la correlación de Pearson. Se calculan con las regiones del gráfico,
#'   sin la fila Perú. Son un cálculo propio, no del IPE.
#' @return Un gráfico de ggplot2.
#' @family bivalor
#' @examples
#' \dontrun{
#' bivalor_dispersion(2025, "INF1", "SAL1")
#' bivalor_dispersion(2025, "INF1", "SAL1",
#'                    resaltar = c("Loreto", "Puno"), mostrar_recta = TRUE)
#' }
#' @export
bivalor_dispersion <- function(edicion = NULL,
                               ind_x = NULL,
                               ind_y = NULL,
                               regiones = "ALL",
                               usar_codigos = TRUE,
                               incluir_peru = FALSE,
                               paleta = c("incorer", "ipe", "okabe_ito",
                                          "viridis", "mono"),
                               color_mono = "#2C7774",
                               modo = c("normal", "resaltar"),
                               highlight_regiones = character(0),
                               highlight_color = "#C22F12",
                               mostrar_leyenda = TRUE,
                               resaltar = NULL,
                               mostrar_recta = FALSE) {

  # ---- Validaciones ----
  edicion <- .una_edicion(edicion)
  paleta  <- .elegir(paleta, c(.paletas_discretas, "mono"))
  modo    <- .elegir(modo, c("normal", "resaltar"))
  if (is.null(resaltar)) resaltar <- highlight_regiones

  # ---- Datos: una fila por región con los dos indicadores ----
  par <- .par_indicadores(edicion, ind_x, ind_y, regiones, usar_codigos,
                          incluir_peru)
  en_x <- dplyr::filter(par$datos, .data$ind_cod == par$x)
  en_y <- dplyr::filter(par$datos, .data$ind_cod == par$y)
  df <- dplyr::inner_join(
    dplyr::select(en_x, "region", x = "valor"),
    dplyr::select(en_y, "region", y = "valor"),
    by = "region"
  ) |>
    dplyr::filter(!is.na(.data$x), !is.na(.data$y))
  if (!nrow(df)) {
    stop("Ninguna región tiene datos en los dos indicadores.", call. = FALSE)
  }

  # ---- Regiones resaltadas ----
  resaltadas <- .resaltadas(resaltar, df$region, usar_codigos)
  if (modo == "resaltar" && !length(resaltadas)) {
    stop("Indica en `resaltar` qué regiones se destacan.", call. = FALSE)
  }
  df$frente <- !length(resaltadas) | df$region %in% resaltadas

  # ---- Recta de regresión y correlación ----
  recta <- if (isTRUE(mostrar_recta)) .recta(dplyr::filter(df, .data$region != "Perú"))

  # ---- Puntos: un solo color con nombres, o un color por región ----
  p <- ggplot2::ggplot(df, ggplot2::aes(.data$x, .data$y))
  if (!is.null(recta)) {
    p <- p + ggplot2::geom_abline(
      intercept = recta$origen, slope = recta$pendiente, linetype = "42",
      linewidth = 0.5, colour = .color[["gris"]]
    )
  }
  if (length(resaltadas) || paleta %in% c("incorer", "mono")) {
    color <- if (length(resaltadas)) {
      highlight_color
    } else if (paleta == "mono") {
      color_mono
    } else {
      .color[["dato"]]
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

  # ---- Textos ----
  nombres <- .nombre_indicador(c(par$x, par$y))
  eje <- function(i, datos) {
    unidad <- .minuscula(.unidad_corta(.unidad_de(datos)))
    .cortar(paste0(nombres[i], " (", unidad, ")"), 70)
  }
  p +
    ggplot2::scale_x_continuous(labels = .marca_eje) +
    ggplot2::scale_y_continuous(labels = .marca_eje) +
    ggplot2::labs(
      title    = .cortar(paste(nombres[1], "y", .minuscula(nombres[2])), 60),
      subtitle = paste0(
        "Un punto por región, INCORE ", edicion,
        if (!is.null(recta)) sprintf(". Correlación de Pearson: %.2f", recta$pearson)
      ),
      x        = eje(1, en_x),
      y        = eje(2, en_y),
      caption  = .cortar(paste0(
        gsub("\n", " ", .nota_fuente(par$datos)),
        if (!is.null(recta)) " La recta y la correlación son un cálculo propio."
      ), 110)
    ) +
    tema_incore()
}

# Recta de mínimos cuadrados. Necesita tres regiones y datos que varíen.
.recta <- function(df) {
  if (nrow(df) < 3 || stats::sd(df$x) == 0 || stats::sd(df$y) == 0) {
    message("No hay datos suficientes para la recta.")
    return(NULL)
  }
  pendiente <- stats::cov(df$x, df$y) / stats::var(df$x)
  list(
    pendiente = pendiente,
    origen    = mean(df$y) - pendiente * mean(df$x),
    pearson   = stats::cor(df$x, df$y)
  )
}
