#' @rdname indc_tabla
#' @export
valor_tabla <- function(ediciones = NULL,
                        pilar = NULL,
                        indicadores = "ALL",
                        regiones = "ALL",
                        usar_codigos = TRUE,
                        incluir_peru = FALSE,
                        largo = FALSE,
                        gt = FALSE,
                        verbose = FALSE) {
  .tabla_indicadores(
    tipo         = "valor",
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
