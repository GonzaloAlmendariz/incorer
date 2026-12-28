#' Valores de cada región en los indicadores de un pilar
#'
#' Cada punto es una región. `indc_dispersion()` usa el puntaje de 0 a 10 y
#' muestra un indicador por fila. `valor_dispersion()` usa la unidad original y
#' muestra un indicador por panel, con su propia escala.
#'
#' @inheritParams parametros
#' @inheritParams general_dispersion_pilares
#' @param pilar Pilar, por código o nombre. Se puede omitir si `indicadores`
#'   nombra los indicadores.
#' @param indicadores `"ALL"` o un vector de códigos, números o nombres.
#' @param jitter_height Desplazamiento sobre el eje de los datos. Con 0, cada
#'   punto queda en su dato exacto.
#' @param mostrar_leyenda Si es `TRUE`, muestra la leyenda cuando los colores
#'   distinguen regiones.
#' @return Un gráfico de ggplot2.
#' @family indicador
#' @examples
#' \dontrun{
#' indc_dispersion(2025, "INF", resaltar = c("Loreto", "Lima*"))
#' valor_dispersion(2025, "SAL", resaltar = "Puno")
#' }
#' @export
indc_dispersion <- function(edicion = NULL,
                            pilar = NULL,
                            indicadores = "ALL",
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
  .dispersion_indicadores(
    tipo         = "puntaje",
    edicion      = .una_edicion(edicion),
    pilar        = pilar,
    indicadores  = indicadores,
    regiones     = regiones,
    usar_codigos = usar_codigos,
    paleta       = paleta,
    promedio     = .marca_promedio(mostrar_promedio, promedio_shape,
                                   promedio_size, promedio_color, promedio_fill),
    ancho        = jitter_width,
    alto         = jitter_height,
    leyenda      = mostrar_leyenda,
    resaltar     = resaltar
  )
}
