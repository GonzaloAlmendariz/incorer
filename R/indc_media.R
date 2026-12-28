#' Distancia de cada región al promedio en un indicador
#'
#' `indc_media()` usa el puntaje de 0 a 10 y `valor_media()`, el valor en su unidad
#' original.
#'
#' El promedio se calcula con las regiones seleccionadas, salvo que se pida
#' `promedio_nacional = TRUE`. El subtítulo indica cuántas regiones promedia.
#'
#' En `valor_media()` los colores siguen el sentido del indicador. Si un valor mayor
#' es un peor resultado, como en la anemia, las regiones por encima del promedio
#' llevan `color_abajo`.
#'
#' @inheritParams parametros
#' @inheritParams general_media
#' @param indicador Indicador, por código, número o nombre.
#' @param subtitulo_nombre Nombre anterior de `label_indicador`. Con `FALSE` equivale
#'   a `"codigo"`.
#' @return Un gráfico de ggplot2.
#' @family indicador
#' @examples
#' \dontrun{
#' indc_media(2025, "EDU2", regiones = "gr_sur", promedio_nacional = TRUE)
#' valor_media(2025, "SAL2", resaltar = "Puno")
#' }
#' @export
indc_media <- function(edicion = NULL,
                       indicador = NULL,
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
                       label_indicador = c("nombre", "codigo"),
                       promedio_nacional = FALSE,
                       resaltar = NULL,
                       subtitulo_nombre = NULL) {
  .media_indicador(
    tipo              = "puntaje",
    edicion           = .una_edicion(edicion),
    indicador         = indicador,
    regiones          = regiones,
    usar_codigos      = usar_codigos,
    promedio_nacional = promedio_nacional,
    esquema           = .elegir(esquema, .esquemas),
    color_arriba      = color_arriba,
    color_abajo       = color_abajo,
    paleta_region     = paleta_region,
    color_mono        = color_mono,
    leyenda           = mostrar_leyenda,
    label_indicador   = .elegir_label(label_indicador, subtitulo_nombre),
    resaltar          = resaltar
  )
}
