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
#' @family general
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
                          mostrar_leyenda = FALSE,
                          resaltar = NULL) {

  # ---- Validaciones ----
  edicion       <- .una_edicion(edicion)
  pilar         <- .pilar_o_general(pilar, usar_codigos)
  esquema       <- .elegir(esquema, .esquemas)
  paleta_region <- .elegir(paleta_region, .paletas_discretas)

  # ---- Datos y promedio ----
  df <- .datos(
    tipo         = "puntaje",
    ediciones    = edicion,
    pilar        = pilar,
    indicador    = "GEN",
    regiones     = regiones,
    usar_codigos = usar_codigos
  ) |>
    dplyr::mutate(texto = .formato_valor(.data$valor, .puntaje))
  promedio <- .promedio(df, promedio_nacional, "puntaje", edicion, pilar, "GEN")

  # ---- Gráfico ----
  textos <- .titulo_general(pilar, edicion)
  .g_media(
    df,
    promedio      = promedio,
    titulo        = textos$titulo,
    subtitulo     = textos$subtitulo,
    nota          = .fuente_ipe(),
    esquema       = esquema,
    color_arriba  = color_arriba,
    color_abajo   = color_abajo,
    paleta_region = paleta_region,
    color_mono    = color_mono,
    leyenda       = mostrar_leyenda,
    resaltar      = resaltar,
    usar_codigos  = usar_codigos
  )
}
