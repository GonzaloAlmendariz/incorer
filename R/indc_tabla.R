#' Tablas de los indicadores de un pilar
#'
#' `indc_tabla()` devuelve los puntajes de 0 a 10 y `valor_tabla()`, los valores
#' en su unidad original.
#'
#' @inheritParams parametros
#' @param pilar Pilar, por código o nombre. Se puede omitir si `indicadores`
#'   nombra los indicadores.
#' @return Un tibble con una columna por indicador y edición, como `EDU2_2025`.
#'   Con `largo = TRUE`, una fila por región, edición e indicador. Con
#'   `gt = TRUE`, una tabla gt.
#' @examples
#' \dontrun{
#' indc_tabla(2025, "EDU")
#' valor_tabla(2024:2025, "EDU", indicadores = c("EDU2", "EDU3"), gt = TRUE)
#' }
#' @export
indc_tabla <- function(ediciones = NULL,
                       pilar,
                       indicadores = "ALL",
                       regiones = "ALL",
                       usar_codigos = TRUE,
                       incluir_peru = FALSE,
                       largo = FALSE,
                       gt = FALSE,
                       verbose = FALSE) {
  if (missing(pilar)) pilar <- NULL
  .tabla_indicadores("puntaje", .varias_ediciones(ediciones), pilar,
                     indicadores, regiones, usar_codigos, incluir_peru, largo,
                     gt, verbose)
}
