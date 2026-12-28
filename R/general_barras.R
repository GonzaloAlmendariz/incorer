#' Ranking de regiones por puntaje general
#'
#' Gráfico de barras con el puntaje general del índice o de un pilar.
#'
#' @inheritParams parametros
#' @param pilar Pilar, por código o nombre. Con `NULL` se usa el índice general.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_barras(2025)
#' general_barras(2025, pilar = "SAL", resaltar = "gr_selva")
#' }
#' @export
general_barras <- function(edicion = NULL,
                           pilar = NULL,
                           regiones = "ALL",
                           usar_codigos = TRUE,
                           incluir_peru = FALSE,
                           paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                           mostrar_leyenda = FALSE,
                           resaltar = NULL) {
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  pilar <- if (is.null(pilar)) "GEN" else .un_pilar(pilar, usar_codigos)
  df <- .datos("puntaje", edicion, pilar, "GEN", regiones, usar_codigos,
               incluir_peru)
  df$texto <- .formato_valor(df$valor, .puntaje)
  txt <- .titulo_general(pilar, edicion)
  .g_barras(df, txt$titulo, txt$subtitulo, .fuente_ipe(), paleta,
            mostrar_leyenda, resaltar, usar_codigos, limites = c(0, 10),
            eje = "Puntaje (0 a 10)")
}
