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
#' @family general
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
                                       promedio_color = "#13201F",
                                       promedio_fill = "white",
                                       jitter_width = 0.08,
                                       jitter_height = 0,
                                       resaltar = NULL,
                                       mostrar_leyenda = TRUE) {

  # ---- Validaciones ----
  edicion <- .una_edicion(edicion)
  pilares <- .elegir_pilares(pilares, usar_codigos)
  paleta  <- .elegir(paleta, .paletas_discretas)

  # ---- Datos: una fila del gráfico por pilar ----
  df <- .datos(
    tipo         = "puntaje",
    ediciones    = edicion,
    pilar        = pilares,
    indicador    = "GEN",
    regiones     = regiones,
    usar_codigos = usar_codigos
  ) |>
    dplyr::mutate(categoria = factor(.nombre_pilar(.data$pilar_cod),
                                     rev(.nombre_pilar(pilares))))

  # ---- Gráfico ----
  .g_puntos(
    df,
    titulo       = .nombre_pilar("GEN"),
    subtitulo    = paste0("Puntaje por pilar, INCORE ", edicion),
    nota         = .fuente_ipe(),
    paleta       = paleta,
    resaltar     = resaltar,
    usar_codigos = usar_codigos,
    promedio     = .marca_promedio(mostrar_promedio, promedio_shape,
                                   promedio_size, promedio_color, promedio_fill),
    ancho        = jitter_width,
    alto         = jitter_height,
    leyenda      = mostrar_leyenda
  )
}
