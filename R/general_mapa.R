#' Mapa del puntaje general
#'
#' @inheritParams parametros
#' @param pilar Pilar, por código o nombre. Con `NULL` se usa el índice general.
#' @param mapa_sf Mapa propio, en formato `sf` y con la columna `region`. Por
#'   defecto se usa [peru_mapa].
#' @param paleta Paleta de colores continua.
#' @param simplificar Tolerancia para simplificar los límites, en grados. Con 0
#'   no se simplifican.
#' @param zoom Si es `TRUE`, acerca el mapa a las regiones seleccionadas.
#' @param expand_zoom Margen alrededor de las regiones, como proporción.
#' @param etiquetas Rótulos: `"region"` muestra el nombre y el dato, `"repel"`
#'   solo el dato sin superposiciones, `"texto"` el dato dentro de cada región y
#'   `"ninguna"` los omite.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_mapa(2025)
#' general_mapa(2025, regiones = "gr_sur", zoom = TRUE, etiquetas = "region")
#' }
#' @export
general_mapa <- function(edicion = NULL,
                         regiones = "ALL",
                         usar_codigos = TRUE,
                         mapa_sf = NULL,
                         paleta = c("incorer", "blues", "greens", "viridis",
                                    "cividis", "magma", "divergente"),
                         simplificar = 0,
                         zoom = FALSE,
                         expand_zoom = 0.04,
                         etiquetas = c("region", "repel", "texto", "ninguna"),
                         pilar = NULL) {
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_continuas)
  etiquetas <- .elegir(etiquetas, .etiquetas_mapa)
  pilar <- if (is.null(pilar)) "GEN" else .un_pilar(pilar, usar_codigos)
  df <- .datos("puntaje", edicion, pilar, "GEN", regiones, usar_codigos)
  txt <- .titulo_general(pilar, edicion)
  .g_mapa(df, txt$titulo, txt$subtitulo, .fuente_ipe(), paleta, c(0, 10),
          "Puntaje (0 a 10)", .puntaje, mapa_sf, simplificar, zoom,
          expand_zoom, etiquetas)
}
