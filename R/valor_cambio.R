#' @rdname cambio
#' @export
valor_cambio <- function(desde,
                         hasta = NULL,
                         indicador = NULL,
                         regiones = "ALL",
                         usar_codigos = TRUE,
                         incluir_peru = FALSE,
                         resaltar = NULL) {

  # ---- Validaciones ----
  ediciones <- .dos_ediciones(desde, hasta)
  ind       <- .un_indicador(indicador, usar_codigos)

  # ---- Datos ----
  df <- .datos(
    tipo         = "valor",
    ediciones    = ediciones,
    pilar        = .pilares,
    indicador    = ind,
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru
  )
  unidad <- .unidad_de(df)

  # ---- Gráfico ----
  .g_cambio(
    df,
    ediciones    = ediciones,
    titulo       = .nombre_indicador(ind),
    subtitulo    = unidad,
    nota         = .nota_fuente(df),
    eje          = .cortar(.unidad_corta(unidad), 60),
    unidad       = unidad,
    sentido      = .sentido_indicador(ind, ediciones),
    resaltar     = resaltar,
    usar_codigos = usar_codigos
  )
}
