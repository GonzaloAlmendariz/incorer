#' @rdname indc_media
#' @export
valor_media <- function(edicion = NULL,
                        indicador = NULL,
                        regiones = "ALL",
                        usar_codigos = TRUE,
                        esquema = c("binario", "divergente", "semaforo",
                                    "region", "monocromo"),
                        color_arriba = "#1F6564",
                        color_abajo = "#A86400",
                        paleta_region = c("incorer", "ipe", "okabe_ito",
                                          "viridis"),
                        color_mono = "#2C7774",
                        mostrar_leyenda = TRUE,
                        label_indicador = c("nombre", "codigo"),
                        promedio_nacional = FALSE,
                        resaltar = NULL) {
  .media_indicador(
    tipo              = "valor",
    edicion           = .una_edicion(edicion),
    indicador         = indicador,
    regiones          = regiones,
    usar_codigos      = usar_codigos,
    promedio_nacional = promedio_nacional,
    esquema           = .elegir(esquema, .esquemas),
    color_arriba      = color_arriba,
    color_abajo       = color_abajo,
    paleta_region     = paleta_region,
    color_mono        = color_mono,
    leyenda           = mostrar_leyenda,
    label_indicador   = .elegir_label(label_indicador),
    resaltar          = resaltar
  )
}
