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
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  etiquetas_pilares <- .elegir(etiquetas_pilares, c("corto", "largo"))
  auto <- is.null(regiones) || identical(regiones, "AUTO3")
  df <- .datos("puntaje", edicion, .pilares, "GEN",
               if (auto) "ALL" else regiones, usar_codigos)
  df$eje <- df$pilar_cod
  if (auto) {
    elegidas <- .auto3(df)
    df <- df[df$region %in% elegidas, ]
    df <- df[order(match(df$region, elegidas)), ]
  }
  nombres <- .nombre_pilar(.pilares)
  if (etiquetas_pilares == "corto") nombres <- .cortar(nombres, 10)
  .g_radar(df, stats::setNames(nombres, .pilares),
           "Índice de Competitividad Regional",
           paste0("Puntaje por pilar (0 a 10), INCORE ", edicion),
           paleta, alpha, mostrar_puntos, max_regiones)
}
