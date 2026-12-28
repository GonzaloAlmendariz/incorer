#' @rdname indc_barras
#' @export
valor_barras <- function(edicion = NULL,
                         pilar = NULL,
                         indicador = NULL,
                         regiones = "ALL",
                         usar_codigos = TRUE,
                         incluir_peru = FALSE,
                         paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                         mostrar_leyenda = FALSE,
                         label_indicador = c("nombre", "codigo"),
                         resaltar = NULL) {
  .barras_indicador(
    tipo            = "valor",
    edicion         = .una_edicion(edicion),
    pilar           = pilar,
    indicador       = indicador,
    regiones        = regiones,
    usar_codigos    = usar_codigos,
    incluir_peru    = incluir_peru,
    paleta          = paleta,
    leyenda         = mostrar_leyenda,
    resaltar        = resaltar,
    label_indicador = .elegir_label(label_indicador)
  )
}
