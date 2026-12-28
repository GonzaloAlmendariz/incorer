#' @rdname indc_mapa
#' @export
valor_mapa <- function(edicion = NULL,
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
  .mapa_indicador("valor", .una_edicion(edicion), indicador, pilar, regiones,
                  usar_codigos, mapa_sf, paleta, simplificar, zoom, expand_zoom,
                  etiquetas, subtitulo_nombre)
}
