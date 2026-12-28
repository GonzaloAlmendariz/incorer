#' Cambio de cada región entre dos ediciones
#'
#' `general_cambio()` usa el puntaje general o el de un pilar, `indc_cambio()` el
#' puntaje de un indicador y `valor_cambio()` su valor en la unidad original. Las
#' regiones se ordenan de la mayor mejora al mayor retroceso. En
#' `valor_cambio()`, una reducción es una mejora si el indicador funciona así en
#' el índice, como en la anemia. "Sin cambio" reúne las diferencias que, con los
#' decimales del gráfico, se escriben como cero.
#'
#' @inheritParams parametros
#' @param desde,hasta Ediciones que se comparan. Si se omite `hasta`, se usa la
#'   más reciente.
#' @param pilar En `general_cambio()`, el pilar, por código o nombre. Con `NULL`
#'   se usa el índice general.
#' @return Un gráfico de ggplot2.
#' @family cambio
#' @examples
#' \dontrun{
#' general_cambio(2021, 2025)
#' general_cambio(2021, 2025, pilar = "SAL", regiones = "gr_sierra")
#' valor_cambio(2021, 2025, "INF7")
#' }
#' @name cambio
NULL

#' @rdname cambio
#' @export
general_cambio <- function(desde,
                           hasta = NULL,
                           pilar = NULL,
                           regiones = "ALL",
                           usar_codigos = TRUE,
                           incluir_peru = FALSE,
                           resaltar = NULL) {

  # ---- Validaciones ----
  ediciones <- .dos_ediciones(desde, hasta)
  pilar     <- .pilar_o_general(pilar, usar_codigos)

  # ---- Datos ----
  df <- .datos(
    tipo         = "puntaje",
    ediciones    = ediciones,
    pilar        = pilar,
    indicador    = "GEN",
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru
  )

  # ---- Gráfico ----
  .g_cambio(
    df,
    ediciones    = ediciones,
    titulo       = .nombre_pilar(pilar),
    subtitulo    = if (pilar == "GEN") "Puntaje general" else "Puntaje del pilar",
    nota         = .fuente_ipe(),
    eje          = .eje_puntaje,
    unidad       = .puntaje,
    limites      = c(0, 10),
    resaltar     = resaltar,
    usar_codigos = usar_codigos
  )
}
