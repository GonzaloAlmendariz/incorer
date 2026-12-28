#' Radar de los indicadores de un pilar
#'
#' @inheritParams parametros
#' @inheritParams general_radar
#' @param pilar Pilar, por código o nombre. Se puede omitir si `indicadores`
#'   nombra los indicadores.
#' @param indicadores `"ALL"` o un vector con al menos tres indicadores.
#' @param etiquetas_indicadores Nombre anterior de `label_indicador`.
#' @return Un gráfico de ggplot2.
#' @family indicador
#' @examples
#' \dontrun{
#' indc_radar(2025, "EDU", regiones = c("AQP", "LOR"))
#' }
#' @export
indc_radar <- function(edicion = NULL,
                       pilar = NULL,
                       indicadores = "ALL",
                       regiones = "AUTO3",
                       usar_codigos = TRUE,
                       label_indicador = c("nombre", "codigo"),
                       max_regiones = 6,
                       alpha = 0.12,
                       paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                       mostrar_puntos = TRUE,
                       etiquetas_indicadores = NULL) {

  # ---- Validaciones ----
  edicion         <- .una_edicion(edicion)
  paleta          <- .elegir(paleta, .paletas_discretas)
  label_indicador <- .elegir_label(label_indicador, etiquetas_indicadores)
  pilar           <- .pilar_de(pilar, indicadores, usar_codigos)
  codigos         <- .indicadores_pilar(indicadores, pilar, usar_codigos)

  # ---- Datos: un puntaje por región e indicador ----
  df <- .datos_radar(edicion, pilar, codigos, regiones, usar_codigos) |>
    dplyr::mutate(eje = .data$ind_cod)

  # ---- Rótulos de los ejes ----
  nombres <- .rotulo_indicador(codigos, label_indicador)
  if (label_indicador == "nombre") nombres <- .cortar(nombres, 20)

  # ---- Gráfico ----
  .g_radar(
    df,
    ejes         = stats::setNames(nombres, codigos),
    titulo       = .nombre_pilar(pilar),
    subtitulo    = paste0("Puntaje por indicador (0 a 10), INCORE ", edicion),
    paleta       = paleta,
    alpha        = alpha,
    puntos       = mostrar_puntos,
    max_regiones = max_regiones,
    pedidas      = regiones,
    usar_codigos = usar_codigos
  )
}
