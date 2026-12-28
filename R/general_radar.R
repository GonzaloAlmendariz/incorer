#' Radar de los seis pilares
#'
#' Compara el perfil de varias regiones en los seis pilares del índice.
#'
#' @inheritParams parametros
#' @param regiones Vector de códigos, nombres o grupos. Con `"AUTO3"` se eligen
#'   la región de mayor promedio, la central y la de menor promedio.
#' @param max_regiones Número de regiones a partir del cual se advierte que las
#'   líneas se superponen.
#' @param alpha Opacidad del relleno, de 0 a 1.
#' @param etiquetas_pilares Con `"corto"`, el nombre de cada pilar se divide en
#'   varias líneas. Con `"largo"` va en una sola.
#' @return Un gráfico de ggplot2.
#' @family general
#' @examples
#' \dontrun{
#' general_radar(2025, regiones = c("AQP", "CUS", "LAL"))
#' }
#' @export
general_radar <- function(edicion = NULL,
                          regiones = "AUTO3",
                          usar_codigos = TRUE,
                          max_regiones = 6,
                          alpha = 0.12,
                          paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                          mostrar_puntos = TRUE,
                          etiquetas_pilares = c("corto", "largo")) {

  # ---- Validaciones ----
  edicion           <- .una_edicion(edicion)
  paleta            <- .elegir(paleta, .paletas_discretas)
  etiquetas_pilares <- .elegir(etiquetas_pilares, c("corto", "largo"))

  # ---- Datos: un puntaje por región y pilar ----
  df <- .datos_radar(edicion, .pilares, "GEN", regiones, usar_codigos) |>
    dplyr::mutate(eje = .data$pilar_cod)

  # ---- Rótulos de los ejes ----
  nombres <- .nombre_pilar(.pilares)
  if (etiquetas_pilares == "corto") nombres <- .cortar(nombres, 10)

  # ---- Gráfico ----
  .g_radar(
    df,
    ejes         = stats::setNames(nombres, .pilares),
    titulo       = .nombre_pilar("GEN"),
    subtitulo    = paste0("Puntaje por pilar (0 a 10), INCORE ", edicion),
    paleta       = paleta,
    alpha        = alpha,
    puntos       = mostrar_puntos,
    max_regiones = max_regiones,
    pedidas      = regiones,
    usar_codigos = usar_codigos
  )
}
