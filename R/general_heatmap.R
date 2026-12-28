#' Mapa de calor del puntaje general por edición
#'
#' @inheritParams parametros
#' @param ordenar Orden de las regiones: `"por_ultimo"` usa la última edición,
#'   `"por_promedio"`, el promedio del periodo, y `"ninguno"` es alfabético.
#' @param paleta Paleta de colores continua.
#' @param anotar Si es `TRUE`, escribe el puntaje en cada celda.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_heatmap(2016:2025, anotar = TRUE)
#' }
#' @export
general_heatmap <- function(ediciones = NULL,
                            regiones = "ALL",
                            usar_codigos = TRUE,
                            ordenar = c("por_ultimo", "por_promedio",
                                        "ninguno"),
                            paleta = c("incorer", "blues", "greens", "viridis",
                                       "cividis", "magma", "divergente"),
                            anotar = FALSE,
                            mostrar_leyenda = TRUE) {
  ediciones <- .varias_ediciones(ediciones, 2L)
  ordenar <- .elegir(ordenar, c("por_ultimo", "por_promedio", "ninguno"))
  paleta <- .elegir(paleta, .paletas_continuas)
  df <- .datos("puntaje", ediciones, "GEN", "GEN", regiones, usar_codigos)
  df$columna <- factor(df$edicion, levels = ediciones)
  .g_calor(df, "Índice de Competitividad Regional",
           paste0("Puntaje general, ", .con_edicion(ediciones)), paleta,
           ordenar, anotar, mostrar_leyenda)
}
