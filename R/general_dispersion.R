#' Puntaje de cada región en los pilares
#'
#' Cada punto es una región y cada fila, un pilar.
#'
#' @inheritParams parametros
#' @param pilares `"ALL"` para los seis pilares, o un vector de códigos o
#'   nombres.
#' @param mostrar_promedio Si es `TRUE`, marca el promedio de las regiones.
#' @param promedio_shape,promedio_size,promedio_color,promedio_fill Forma,
#'   tamaño, borde y relleno de la marca del promedio.
#' @param jitter_width Separación de los puntos dentro de la fila.
#' @param jitter_height Desplazamiento sobre el eje del puntaje. Con 0, cada
#'   punto queda en su puntaje exacto.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_dispersion_pilares(2025, resaltar = c("Loreto", "Moquegua"))
#' }
#' @export
general_dispersion_pilares <- function(edicion = NULL,
                                       regiones = "ALL",
                                       pilares = "ALL",
                                       usar_codigos = TRUE,
                                       paleta = c("incorer", "ipe",
                                                  "okabe_ito", "viridis"),
                                       mostrar_promedio = TRUE,
                                       promedio_shape = 23,
                                       promedio_size = 3.5,
                                       promedio_color = "#331723",
                                       promedio_fill = "white",
                                       jitter_width = 0.08,
                                       jitter_height = 0,
                                       resaltar = NULL) {
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  pilares <- .elegir_pilares(pilares, usar_codigos)
  df <- .datos("puntaje", edicion, pilares, "GEN", regiones, usar_codigos)
  df$categoria <- factor(.nombre_pilar(df$pilar_cod),
                         rev(.nombre_pilar(pilares)))
  subtitulo <- paste0("Puntaje por pilar, INCORE ", edicion)
  if (isTRUE(mostrar_promedio)) {
    subtitulo <- paste0(subtitulo, ". Rombo: promedio de las regiones")
  }
  .g_puntos(df, "Índice de Competitividad Regional", subtitulo, .fuente_ipe(),
            paleta, resaltar, usar_codigos,
            if (isTRUE(mostrar_promedio)) {
              list(shape = promedio_shape, size = promedio_size,
                   color = promedio_color, fill = promedio_fill)
            },
            jitter_width, jitter_height)
}
