#' Valores de cada región en los indicadores de un pilar
#'
#' Cada punto es una región. `indc_dispersion()` usa el puntaje de 0 a 10 y
#' muestra un indicador por fila. `valor_dispersion()` usa la unidad original y
#' muestra un indicador por panel, con su propia escala.
#'
#' @inheritParams general_dispersion_pilares
#' @param pilar Pilar, por código o nombre.
#' @param jitter_height Desplazamiento sobre el eje de los datos. Con 0, cada
#'   punto queda en su dato exacto.
#' @param mostrar_leyenda Si es `TRUE`, muestra la leyenda cuando los colores
#'   distinguen regiones.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_dispersion(2025, "INF", resaltar = c("Loreto", "Lima*"))
#' valor_dispersion(2025, "SAL", resaltar = "Puno")
#' }
#' @export
indc_dispersion <- function(edicion = NULL,
                            pilar,
                            regiones = "ALL",
                            usar_codigos = TRUE,
                            paleta = c("incorer", "ipe", "okabe_ito",
                                       "viridis"),
                            mostrar_promedio = TRUE,
                            promedio_shape = 23,
                            promedio_size = 3.5,
                            promedio_color = "#331723",
                            promedio_fill = "white",
                            jitter_width = 0.08,
                            jitter_height = 0,
                            mostrar_leyenda = TRUE,
                            resaltar = NULL) {
  if (missing(pilar)) pilar <- NULL
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  pilar <- .un_pilar(pilar, usar_codigos)
  codigos <- .indicadores_pilar("ALL", pilar)
  df <- .datos("puntaje", edicion, pilar, codigos, regiones, usar_codigos)
  nombres <- .cortar(.nombre_indicador(codigos), 28)
  df$categoria <- factor(nombres[match(df$ind_cod, codigos)], rev(nombres))
  subtitulo <- paste0("Puntaje por indicador, INCORE ", edicion)
  if (isTRUE(mostrar_promedio)) {
    subtitulo <- paste0(subtitulo, ". Rombo: promedio de las regiones")
  }
  .g_puntos(df, .nombre_pilar(pilar), subtitulo, .fuente_ipe(), paleta, resaltar,
            usar_codigos,
            if (isTRUE(mostrar_promedio)) {
              list(shape = promedio_shape, size = promedio_size,
                   color = promedio_color, fill = promedio_fill)
            },
            jitter_width, jitter_height, mostrar_leyenda)
}
