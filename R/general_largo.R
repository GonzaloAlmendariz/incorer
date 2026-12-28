#' Evolución del puntaje general o de los pilares
#'
#' Con la paleta `"incorer"` y más de siete regiones, el gráfico deja las líneas
#' en gris y destaca la primera y la última. El argumento `resaltar` permite
#' elegir otras.
#'
#' @inheritParams parametros
#' @param modo `"general"` muestra el índice y `"pilares"`, un panel por pilar.
#' @param pilares Pilares que se incluyen con `modo = "pilares"`. Con `NULL` se
#'   incluyen los seis.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_largo(2016:2025, resaltar = c("Moquegua", "Cusco"))
#' general_largo(2020:2025, regiones = c("AQP", "CUS"), modo = "pilares")
#' }
#' @export
general_largo <- function(ediciones = NULL,
                          regiones = "ALL",
                          usar_codigos = TRUE,
                          modo = c("general", "pilares"),
                          pilares = NULL,
                          paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                          mostrar_puntos = TRUE,
                          resaltar = NULL) {
  ediciones <- .varias_ediciones(ediciones, 2L)
  modo <- .elegir(modo, c("general", "pilares"))
  paleta <- .elegir(paleta, .paletas_discretas)
  if (modo == "general") {
    df <- .datos("puntaje", ediciones, "GEN", "GEN", regiones, usar_codigos)
    que <- "Puntaje general"
  } else {
    pilares <- .elegir_pilares(pilares, usar_codigos)
    df <- .datos("puntaje", ediciones, pilares, "GEN", regiones, usar_codigos)
    df$panel <- factor(.nombre_pilar(df$pilar_cod), .nombre_pilar(pilares))
    que <- "Puntaje por pilar"
  }
  .g_largo(df, ediciones, "Índice de Competitividad Regional",
           paste0(que, ", ", .con_edicion(ediciones)), .fuente_ipe(), paleta,
           mostrar_puntos, resaltar, usar_codigos, eje = "Puntaje (0 a 10)")
}
