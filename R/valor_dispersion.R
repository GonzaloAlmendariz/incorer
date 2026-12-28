#' @rdname indc_dispersion
#' @export
valor_dispersion <- function(edicion = NULL,
                             pilar = NULL,
                             indicadores = "ALL",
                             regiones = "ALL",
                             usar_codigos = TRUE,
                             paleta = c("incorer", "ipe", "okabe_ito",
                                        "viridis"),
                             mostrar_promedio = FALSE,
                             promedio_shape = 23,
                             promedio_size = 3.5,
                             promedio_color = "#331723",
                             promedio_fill = "white",
                             jitter_width = 0.08,
                             jitter_height = 0,
                             mostrar_leyenda = TRUE,
                             resaltar = NULL) {
  .dispersion_indicadores(
    tipo         = "valor",
    edicion      = .una_edicion(edicion),
    pilar        = pilar,
    indicadores  = indicadores,
    regiones     = regiones,
    usar_codigos = usar_codigos,
    paleta       = paleta,
    promedio     = .marca_promedio(mostrar_promedio, promedio_shape,
                                   promedio_size, promedio_color, promedio_fill),
    ancho        = jitter_width,
    alto         = jitter_height,
    leyenda      = mostrar_leyenda,
    resaltar     = resaltar
  )
}
