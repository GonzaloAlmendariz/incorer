#' @rdname indc_largo
#' @param label_indicador `"nombre"` o `"codigo"`, para el título de los paneles.
#' @export
valor_largo <- function(ediciones = NULL,
                        pilar,
                        indicadores = "ALL",
                        regiones = "ALL",
                        usar_codigos = TRUE,
                        facetear = TRUE,
                        paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                        mostrar_puntos = TRUE,
                        label_indicador = c("nombre", "codigo"),
                        resaltar = NULL) {
  if (missing(pilar)) pilar <- NULL
  label_indicador <- .elegir(label_indicador, c("nombre", "codigo"))
  .largo_indicadores("valor", .varias_ediciones(ediciones, 2L), pilar,
                     indicadores, regiones, usar_codigos, facetear,
                     label_indicador == "nombre", paleta, mostrar_puntos,
                     resaltar)
}
