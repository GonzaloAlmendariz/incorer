#' Mapa de un indicador
#'
#' `indc_mapa()` usa el puntaje de 0 a 10 y `valor_mapa()`, el valor en su unidad
#' original.
#'
#' @inheritParams general_mapa
#' @param indicador Indicador, por código, número o nombre.
#' @param pilar Opcional. Si se indica, se comprueba que el indicador pertenece
#'   a ese pilar.
#' @param subtitulo_nombre Si es `FALSE`, el título usa el código del indicador.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_mapa(2025, "SAL2")
#' valor_mapa(2025, "SAL2", regiones = "gr_sur", zoom = TRUE)
#' }
#' @export
indc_mapa <- function(edicion = NULL,
                      indicador,
                      pilar = NULL,
                      regiones = "ALL",
                      usar_codigos = TRUE,
                      mapa_sf = NULL,
                      paleta = c("incorer", "blues", "greens", "viridis",
                                 "cividis", "magma", "divergente"),
                      simplificar = 0,
                      zoom = FALSE,
                      expand_zoom = 0.04,
                      etiquetas = c("region", "repel", "texto", "ninguna"),
                      subtitulo_nombre = TRUE) {
  if (missing(indicador)) indicador <- NULL
  .mapa_indicador("puntaje", .una_edicion(edicion), indicador, pilar, regiones,
                  usar_codigos, mapa_sf, paleta, simplificar, zoom, expand_zoom,
                  etiquetas, subtitulo_nombre)
}
