#' Evolución de los indicadores de un pilar
#'
#' `indc_largo()` usa el puntaje de 0 a 10 y `valor_largo()`, el valor en su
#' unidad original. Cada indicador ocupa un panel.
#'
#' En `valor_largo()` cada panel tiene su propia escala, porque las unidades son
#' distintas.
#'
#' @inheritParams general_largo
#' @param pilar Pilar, por código o nombre. Se puede omitir si `indicadores`
#'   nombra los indicadores.
#' @param indicadores `"ALL"` o un vector de códigos, números o nombres.
#' @param facetear Si es `FALSE`, los indicadores comparten un panel y se
#'   distinguen por el tipo de línea. `valor_largo()` solo lo permite si los
#'   indicadores tienen la misma unidad.
#' @param facet_label_nombre Si es `FALSE`, los paneles llevan el código del
#'   indicador.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_largo(2016:2025, "EDU", regiones = c("AQP", "CUS", "LOR"))
#' valor_largo(2016:2025, "SAL", indicadores = c("SAL1", "SAL2"),
#'             regiones = "gr_sur", resaltar = "Puno")
#' }
#' @export
indc_largo <- function(ediciones = NULL,
                       pilar,
                       indicadores = "ALL",
                       regiones = "ALL",
                       usar_codigos = TRUE,
                       facetear = TRUE,
                       facet_label_nombre = TRUE,
                       paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                       mostrar_puntos = TRUE,
                       resaltar = NULL) {
  if (missing(pilar)) pilar <- NULL
  .largo_indicadores("puntaje", .varias_ediciones(ediciones, 2L), pilar,
                     indicadores, regiones, usar_codigos, facetear,
                     facet_label_nombre, paleta, mostrar_puntos, resaltar)
}
