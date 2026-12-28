#' Distancia de cada región al promedio
#'
#' Muestra el puntaje general, o el de un pilar, y su distancia al promedio.
#'
#' @inheritParams general_barras
#' @param promedio_nacional Si es `TRUE`, el promedio se calcula con las 25
#'   regiones. Si es `FALSE`, con las regiones seleccionadas.
#' @param esquema Criterio de color: `"binario"` separa por encima y por debajo
#'   del promedio, `"divergente"` usa una escala continua, `"semaforo"` forma
#'   tres grupos con un margen de 0.25 puntos, `"region"` usa un color por
#'   región y `"monocromo"`, uno solo.
#' @param color_arriba,color_abajo Colores para los puntajes por encima y por
#'   debajo del promedio.
#' @param paleta_region Paleta del esquema `"region"`.
#' @param color_mono Color del esquema `"monocromo"`.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_media(2025)
#' general_media(2025, pilar = "SAL", regiones = "gr_sur",
#'               promedio_nacional = TRUE)
#' }
#' @export
general_media <- function(edicion = NULL,
                          pilar = NULL,
                          regiones = "ALL",
                          usar_codigos = TRUE,
                          promedio_nacional = FALSE,
                          esquema = c("binario", "divergente", "semaforo",
                                      "region", "monocromo"),
                          color_arriba = "#0B5E90",
                          color_abajo = "#A0134F",
                          paleta_region = c("incorer", "ipe", "okabe_ito",
                                            "viridis"),
                          color_mono = "#7486EE",
                          mostrar_leyenda = FALSE) {
  edicion <- .una_edicion(edicion)
  esquema <- .elegir(esquema, .esquemas)
  paleta_region <- .elegir(paleta_region, .paletas_discretas)
  pilar <- if (is.null(pilar)) "GEN" else .un_pilar(pilar, usar_codigos)
  df <- .datos("puntaje", edicion, pilar, "GEN", regiones, usar_codigos)
  df$texto <- .formato_valor(df$valor, .puntaje)
  prom <- .promedio(df, promedio_nacional, edicion, pilar, "GEN")
  txt <- .titulo_general(pilar, edicion)
  .g_media(df, prom$valor, prom$texto, txt$titulo, txt$subtitulo, esquema,
           color_arriba, color_abajo, paleta_region, color_mono,
           mostrar_leyenda)
}
