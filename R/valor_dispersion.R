#' @rdname indc_dispersion
#' @export
valor_dispersion <- function(edicion = NULL,
                             pilar,
                             regiones = "ALL",
                             usar_codigos = TRUE,
                             paleta = c("incorer", "ipe", "okabe_ito",
                                        "viridis"),
                             jitter_width = 0.08,
                             jitter_height = 0,
                             mostrar_leyenda = TRUE,
                             resaltar = NULL) {
  if (missing(pilar)) pilar <- NULL
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  pilar <- .un_pilar(pilar, usar_codigos)
  codigos <- .indicadores_pilar("ALL", pilar)
  df <- .datos("valor", edicion, pilar, codigos, regiones, usar_codigos)
  df <- .paneles_valor(df, codigos)
  .g_puntos(df, .nombre_pilar(pilar),
            paste0("Valor por indicador, INCORE ", edicion), .nota_fuente(df),
            paleta, resaltar, usar_codigos, NULL, jitter_width, jitter_height,
            mostrar_leyenda, libre = TRUE)
}
