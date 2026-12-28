#' @rdname indc_distribucion
#' @param incluir_peru Si es `TRUE`, agrega el dato nacional a la distribución.
#' @export
valor_distribucion <- function(edicion = NULL,
                               pilar,
                               indicadores = "ALL",
                               regiones = "ALL",
                               usar_codigos = TRUE,
                               tipo = c("boxplot", "violin"),
                               jitter = FALSE,
                               paleta = c("incorer", "blues", "viridis",
                                          "cividis"),
                               linea_promedio = TRUE,
                               mostrar_leyenda = FALSE,
                               incluir_peru = FALSE) {
  if (missing(pilar)) pilar <- NULL
  .distribucion_indicadores("valor", .una_edicion(edicion), pilar, indicadores,
                            regiones, usar_codigos, tipo, jitter, paleta,
                            linea_promedio, mostrar_leyenda, incluir_peru)
}
