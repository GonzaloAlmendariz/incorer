#' Mapa de un indicador
#'
#' `indc_mapa()` usa el puntaje de 0 a 10 y `valor_mapa()`, el valor en su unidad
#' original.
#'
#' @inheritParams parametros
#' @inheritParams general_mapa
#' @param indicador Indicador, por código, número o nombre.
#' @param pilar Opcional. Si se indica, se comprueba que el indicador pertenece
#'   a ese pilar.
#' @param subtitulo_nombre Nombre anterior de `label_indicador`. Con `FALSE` equivale
#'   a `"codigo"`.
#' @return Un gráfico de ggplot2.
#' @family indicador
#' @examples
#' \dontrun{
#' indc_mapa(2025, "SAL2")
#' valor_mapa(2025, "SAL2", regiones = "gr_sur", zoom = TRUE)
#' }
#' @export
indc_mapa <- function(edicion = NULL,
                      indicador = NULL,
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
                      label_indicador = c("nombre", "codigo"),
                      resaltar = NULL,
                      subtitulo_nombre = NULL) {
  .mapa_indicador(
    tipo            = "puntaje",
    edicion         = .una_edicion(edicion),
    indicador       = indicador,
    pilar           = pilar,
    regiones        = regiones,
    usar_codigos    = usar_codigos,
    mapa_sf         = mapa_sf,
    paleta          = paleta,
    simplificar     = simplificar,
    zoom            = zoom,
    expand_zoom     = expand_zoom,
    etiquetas       = etiquetas,
    label_indicador = .elegir_label(label_indicador, subtitulo_nombre),
    resaltar        = resaltar
  )
}
