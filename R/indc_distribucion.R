#' Distribución de los indicadores de un pilar
#'
#' `indc_distribucion()` usa el puntaje de 0 a 10. `valor_distribucion()` usa la
#' unidad original y muestra un panel por indicador, con su propia escala.
#'
#' @inheritParams general_distribucion
#' @param pilar Pilar, por código o nombre. Se puede omitir si `indicadores`
#'   nombra los indicadores.
#' @param indicadores `"ALL"` o un vector de códigos, números o nombres.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_distribucion(2025, "SAL", jitter = TRUE)
#' valor_distribucion(2025, "SAL", indicadores = c("SAL1", "SAL2"))
#' }
#' @export
indc_distribucion <- function(edicion = NULL,
                              pilar,
                              indicadores = "ALL",
                              regiones = "ALL",
                              usar_codigos = TRUE,
                              tipo = c("boxplot", "violin"),
                              jitter = FALSE,
                              paleta = c("incorer", "blues", "viridis",
                                         "cividis"),
                              linea_promedio = TRUE,
                              mostrar_leyenda = FALSE) {
  if (missing(pilar)) pilar <- NULL
  .distribucion_indicadores("puntaje", .una_edicion(edicion), pilar,
                            indicadores, regiones, usar_codigos, tipo, jitter,
                            paleta, linea_promedio, mostrar_leyenda, FALSE)
}
