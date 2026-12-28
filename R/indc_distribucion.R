#' Distribución de los indicadores de un pilar
#'
#' `indc_distribucion()` usa el puntaje de 0 a 10. `valor_distribucion()` usa la
#' unidad original y muestra un panel por indicador, con su propia escala.
#'
#' @inheritParams general_distribucion
#' @param pilar Pilar, por código o nombre. Se puede omitir si `indicadores`
#'   nombra los indicadores.
#' @param indicadores `"ALL"` o un vector de códigos, números o nombres.
#' @return Un gráfico de ggplot2.
#' @family indicador
#' @examples
#' \dontrun{
#' indc_distribucion(2025, "SAL", jitter = TRUE)
#' valor_distribucion(2025, "SAL", indicadores = c("SAL1", "SAL2"))
#' }
#' @export
indc_distribucion <- function(edicion = NULL,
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
                              resaltar = NULL) {
  .distribucion_indicadores(
    tipo         = "puntaje",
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
    resaltar     = resaltar
  )
}
