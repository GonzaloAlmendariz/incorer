#' Ranking de regiones por puntaje general
#'
#' Gráfico de barras con el puntaje general del índice o de un pilar.
#'
#' @inheritParams parametros
#' @param pilar Pilar, por código o nombre. Con `NULL` se usa el índice general.
#' @return Un gráfico de ggplot2.
#' @family general
#' @examples
#' \dontrun{
#' general_barras(2025)
#' general_barras(2025, pilar = "SAL", resaltar = "gr_selva")
#' }
#' @export
general_barras <- function(edicion = NULL,
                           pilar = NULL,
                           regiones = "ALL",
                           usar_codigos = TRUE,
                           incluir_peru = FALSE,
                           paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                           mostrar_leyenda = FALSE,
                           resaltar = NULL) {

  # ---- Validaciones ----
  edicion <- .una_edicion(edicion)
  pilar   <- .pilar_o_general(pilar, usar_codigos)
  paleta  <- .elegir(paleta, .paletas_discretas)

  # ---- Datos: un puntaje por región ----
  df <- .datos(
    tipo         = "puntaje",
    ediciones    = edicion,
    pilar        = pilar,
    indicador    = "GEN",
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru
  ) |>
    dplyr::mutate(texto = .formato_valor(.data$valor, .puntaje))

  # ---- Gráfico ----
  textos <- .titulo_general(pilar, edicion)
  .g_barras(
    df,
    titulo       = textos$titulo,
    subtitulo    = textos$subtitulo,
    nota         = .fuente_ipe(),
    paleta       = paleta,
    leyenda      = mostrar_leyenda,
    resaltar     = resaltar,
    usar_codigos = usar_codigos,
    limites      = c(0, 10),
    eje          = .eje_puntaje
  )
}
