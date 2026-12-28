#' Tablas de los indicadores de un pilar
#'
#' `indc_tabla()` devuelve los puntajes de 0 a 10 y `valor_tabla()`, los valores
#' en su unidad original.
#'
#' @inheritParams parametros
#' @param pilar Pilar, por código o nombre. Se puede omitir si `indicadores`
#'   nombra los indicadores, que pueden ser de varios pilares.
#' @return Un tibble con una columna por indicador y edición, como `EDU2_2025`.
#'   Con `largo = TRUE`, una fila por región, edición e indicador. Con
#'   `gt = TRUE`, una tabla gt.
#' @family indicador
#' @examples
#' \dontrun{
#' indc_tabla(2025, "EDU")
#' valor_tabla(2025, indicadores = c("SAL2", "EDU1"))
#' valor_tabla(2024:2025, "EDU", indicadores = c("EDU2", "EDU3"), gt = TRUE)
#' }
#' @export
indc_tabla <- function(ediciones = NULL,
                       pilar = NULL,
                       indicadores = "ALL",
                       regiones = "ALL",
                       usar_codigos = TRUE,
                       incluir_peru = FALSE,
                       largo = FALSE,
                       gt = FALSE,
                       verbose = FALSE) {
  .tabla_indicadores(
    tipo         = "puntaje",
    ediciones    = .varias_ediciones(ediciones),
    pilar        = pilar,
    indicadores  = indicadores,
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru,
    largo        = largo,
    gt           = gt,
    verbose      = verbose
  )
}
