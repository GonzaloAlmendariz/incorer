#' Evolución de los indicadores de un pilar
#'
#' `indc_largo()` usa el puntaje de 0 a 10 y `valor_largo()`, el valor en su
#' unidad original. Cada indicador ocupa un panel.
#'
#' En `valor_largo()` cada panel tiene su propia escala, porque las unidades son
#' distintas.
#'
#' @inheritParams parametros
#' @inheritParams general_largo
#' @param pilar Pilar, por código o nombre. Se puede omitir si `indicadores`
#'   nombra los indicadores.
#' @param indicadores `"ALL"` o un vector de códigos, números o nombres.
#' @param facetear Si es `FALSE`, los indicadores comparten un panel y se
#'   distinguen por el tipo de línea. `valor_largo()` solo lo permite si los
#'   indicadores tienen la misma unidad.
#' @param facet_label_nombre Nombre anterior de `label_indicador`. Con `FALSE`
#'   equivale a `"codigo"`.
#' @return Un gráfico de ggplot2.
#' @family indicador
#' @examples
#' \dontrun{
#' indc_largo(2016:2025, "EDU", regiones = c("AQP", "CUS", "LOR"))
#' valor_largo(2016:2025, "SAL", indicadores = c("SAL1", "SAL2"),
#'             regiones = "gr_sur", resaltar = "Puno")
#' }
#' @export
indc_largo <- function(ediciones = NULL,
                       pilar = NULL,
                       indicadores = "ALL",
                       regiones = "ALL",
                       usar_codigos = TRUE,
                       facetear = TRUE,
                       label_indicador = c("nombre", "codigo"),
                       paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                       mostrar_puntos = TRUE,
                       resaltar = NULL,
                       facet_label_nombre = NULL) {
  .largo_indicadores(
    tipo            = "puntaje",
    ediciones       = .varias_ediciones(ediciones, minimo = 2L),
    pilar           = pilar,
    indicadores     = indicadores,
    regiones        = regiones,
    usar_codigos    = usar_codigos,
    facetear        = facetear,
    label_indicador = .elegir_label(label_indicador, facet_label_nombre),
    paleta          = paleta,
    puntos          = mostrar_puntos,
    resaltar        = resaltar
  )
}
