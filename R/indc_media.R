#' Distancia de cada región al promedio en un indicador
#'
#' El promedio se calcula con las regiones seleccionadas, salvo que se pida
#' `promedio_nacional = TRUE`. El subtítulo indica cuántas regiones promedia.
#'
#' @inheritParams general_media
#' @param indicador Indicador, por código, número o nombre.
#' @param subtitulo_nombre Si es `FALSE`, el título usa el código del indicador.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_media(2025, "EDU2", regiones = "gr_sur", promedio_nacional = TRUE)
#' }
#' @export
indc_media <- function(edicion = NULL,
                       indicador,
                       regiones = "ALL",
                       usar_codigos = TRUE,
                       esquema = c("binario", "divergente", "semaforo",
                                   "region", "monocromo"),
                       color_arriba = "#0B5E90",
                       color_abajo = "#A0134F",
                       paleta_region = c("incorer", "ipe", "okabe_ito",
                                         "viridis"),
                       color_mono = "#7486EE",
                       mostrar_leyenda = FALSE,
                       subtitulo_nombre = TRUE,
                       promedio_nacional = FALSE) {
  if (missing(indicador)) indicador <- NULL
  edicion <- .una_edicion(edicion)
  esquema <- .elegir(esquema, .esquemas)
  paleta_region <- .elegir(paleta_region, .paletas_discretas)
  ind <- .un_indicador(indicador, usar_codigos)
  df <- .datos("puntaje", edicion, NULL, ind, regiones, usar_codigos)
  df$texto <- .formato_valor(df$valor, .puntaje)
  prom <- .promedio(df, promedio_nacional, edicion, NULL, ind)
  .g_media(df, prom$valor, prom$texto,
           if (isTRUE(subtitulo_nombre)) .nombre_indicador(ind) else ind,
           paste0("Puntaje del indicador, INCORE ", edicion), esquema,
           color_arriba, color_abajo, paleta_region, color_mono,
           mostrar_leyenda)
}
