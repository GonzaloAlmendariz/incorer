#' @rdname cambio
#' @export
indc_cambio <- function(desde,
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
    tipo         = "puntaje",
    ediciones    = ediciones,
    pilar        = .pilares,
    indicador    = ind,
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru
  )

  # ---- Gráfico ----
  .g_cambio(
    df,
    ediciones    = ediciones,
    titulo       = .nombre_indicador(ind),
    subtitulo    = "Puntaje del indicador",
    nota         = .fuente_ipe(),
    eje          = .eje_puntaje,
    unidad       = .puntaje,
    limites      = c(0, 10),
    resaltar     = resaltar,
    usar_codigos = usar_codigos
  )
}
