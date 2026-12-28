#' @rdname indc_mapa
#' @export
valor_mapa <- function(edicion = NULL,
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
    tipo            = "valor",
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
