#' @rdname indc_distribucion
#' @param incluir_peru Si es `TRUE`, agrega el dato nacional a la distribución.
#' @export
valor_distribucion <- function(edicion = NULL,
                               pilar = NULL,
                               indicadores = "ALL",
                               regiones = "ALL",
                               usar_codigos = TRUE,
                               tipo = c("boxplot", "violin"),
                               jitter = FALSE,
                               paleta = c("incorer", "blues", "viridis",
                                          "cividis"),
                               linea_promedio = TRUE,
                               mostrar_leyenda = FALSE,
                               incluir_peru = FALSE,
                               resaltar = NULL) {
  .distribucion_indicadores(
    tipo         = "valor",
    edicion      = .una_edicion(edicion),
    pilar        = pilar,
    indicadores  = indicadores,
    regiones     = regiones,
    usar_codigos = usar_codigos,
    diagrama     = .elegir(tipo, c("boxplot", "violin")),
    jitter       = jitter,
    paleta       = paleta,
    linea        = linea_promedio,
    leyenda      = mostrar_leyenda,
    resaltar     = resaltar,
    incluir_peru = incluir_peru
  )
}
