#' @rdname indc_tabla
#' @export
valor_tabla <- function(ediciones = NULL,
                        pilar,
                        indicadores = "ALL",
                        regiones = "ALL",
                        usar_codigos = TRUE,
                        incluir_peru = FALSE,
                        largo = FALSE,
                        gt = FALSE,
                        verbose = FALSE) {
  if (missing(pilar)) pilar <- NULL
  .tabla_indicadores("valor", .varias_ediciones(ediciones), pilar, indicadores,
                     regiones, usar_codigos, incluir_peru, largo, gt, verbose)
}
