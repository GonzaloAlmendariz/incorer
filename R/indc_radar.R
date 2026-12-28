#' Radar de los indicadores de un pilar
#'
#' @inheritParams general_radar
#' @param pilar Pilar, por código o nombre. Se puede omitir si `indicadores`
#'   nombra los indicadores.
#' @param indicadores `"ALL"` o un vector con al menos tres indicadores.
#' @param etiquetas_indicadores `"nombre"` o `"codigo"`.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_radar(2025, "EDU", regiones = c("AQP", "LOR"))
#' }
#' @export
indc_radar <- function(edicion = NULL,
                       pilar,
                       indicadores = "ALL",
                       regiones = "AUTO3",
                       usar_codigos = TRUE,
                       etiquetas_indicadores = c("nombre", "codigo"),
                       max_regiones = 6,
                       alpha = 0.12,
                       paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                       mostrar_puntos = TRUE) {
  if (missing(pilar)) pilar <- NULL
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  etiquetas_indicadores <- .elegir(etiquetas_indicadores,
                                   c("nombre", "codigo"))
  pilar <- .pilar_de(pilar, indicadores, usar_codigos)
  codigos <- .indicadores_pilar(indicadores, pilar, usar_codigos)
  auto <- is.null(regiones) || identical(regiones, "AUTO3")
  df <- .datos("puntaje", edicion, pilar, codigos,
               if (auto) "ALL" else regiones, usar_codigos)
  df$eje <- df$ind_cod
  if (auto) {
    elegidas <- .auto3(.un_valor(df))
    df <- df[df$region %in% elegidas, ]
    df <- df[order(match(df$region, elegidas)), ]
  }
  nombres <- if (etiquetas_indicadores == "nombre") {
    .cortar(.nombre_indicador(codigos), 20)
  } else {
    codigos
  }
  .g_radar(df, stats::setNames(nombres, codigos), .nombre_pilar(pilar),
           paste0("Puntaje por indicador (0 a 10), INCORE ", edicion), paleta,
           alpha, mostrar_puntos, max_regiones)
}
