#' @rdname indc_largo
#' @export
valor_largo <- function(ediciones = NULL,
                        pilar = NULL,
                        indicadores = "ALL",
                        regiones = "ALL",
                        usar_codigos = TRUE,
                        facetear = TRUE,
                        paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                        mostrar_puntos = TRUE,
                        label_indicador = c("nombre", "codigo"),
                        resaltar = NULL) {
  .largo_indicadores(
    tipo            = "valor",
    ediciones       = .varias_ediciones(ediciones, minimo = 2L),
    pilar           = pilar,
    indicadores     = indicadores,
    regiones        = regiones,
    usar_codigos    = usar_codigos,
    facetear        = facetear,
    label_indicador = .elegir_label(label_indicador),
    paleta          = paleta,
    puntos          = mostrar_puntos,
    resaltar        = resaltar
  )
}
