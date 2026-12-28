#' @rdname brecha_regiones
#' @export
general_brechas <- function(ediciones = NULL,
                            pilar = NULL,
                            n = 5,
                            usar_codigos = TRUE,
                            region = NULL) {
  .g_brechas(ediciones, pilar, n, usar_codigos, region)
}
