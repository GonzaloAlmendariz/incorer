#' Mapa de calor de indicadores
#'
#' @inheritParams general_heatmap
#' @param modo `"indicadores"` compara los indicadores de un pilar en una
#'   edición. `"tiempo"` sigue un indicador en varias ediciones.
#' @param pilar Pilar, para el modo `"indicadores"`.
#' @param indicador Indicador, para el modo `"tiempo"`.
#' @param edicion Edición, para el modo `"indicadores"`. Si se omite, se usa la más
#'   reciente.
#' @param ediciones Ediciones, para el modo `"tiempo"`. Si se omiten, se usan
#'   todas.
#' @param ordenar Orden de las regiones: `"ninguno"` es alfabético,
#'   `"por_ultimo"` usa la última columna y `"por_promedio"`, el promedio de
#'   todas.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_heatmap(pilar = "SAL", edicion = 2025, ordenar = "por_promedio")
#' indc_heatmap("tiempo", indicador = "SAL2", ediciones = 2016:2025)
#' }
#' @export
indc_heatmap <- function(modo = c("indicadores", "tiempo"),
                         pilar = NULL,
                         indicador = NULL,
                         edicion = NULL,
                         ediciones = NULL,
                         regiones = "ALL",
                         usar_codigos = TRUE,
                         ordenar = c("ninguno", "por_ultimo", "por_promedio"),
                         paleta = c("incorer", "blues", "greens", "viridis",
                                    "cividis", "magma", "divergente"),
                         anotar = FALSE,
                         mostrar_leyenda = TRUE) {
  modo <- .elegir(modo, c("indicadores", "tiempo"))
  ordenar <- .elegir(ordenar, c("ninguno", "por_ultimo", "por_promedio"))
  paleta <- .elegir(paleta, .paletas_continuas)
  if (modo == "indicadores") {
    edicion <- .una_edicion(edicion)
    pilar <- .un_pilar(pilar, usar_codigos)
    codigos <- .indicadores_pilar("ALL", pilar)
    df <- .datos("puntaje", edicion, pilar, codigos, regiones, usar_codigos)
    df$columna <- factor(.cortar(.nombre_indicador(df$ind_cod), 14),
                         .cortar(.nombre_indicador(codigos), 14))
    titulo <- .nombre_pilar(pilar)
    subtitulo <- paste0("Puntaje por indicador, INCORE ", edicion)
  } else {
    ediciones <- .varias_ediciones(ediciones, 2L)
    ind <- .resolver_indicador(indicador, pilar, usar_codigos)
    df <- .datos("puntaje", ediciones, NULL, ind, regiones, usar_codigos)
    df$columna <- factor(df$edicion, levels = ediciones)
    titulo <- .nombre_indicador(ind)
    subtitulo <- paste0(
      "Puntaje del indicador, ",
      .con_edicion(unique(df$edicion[!is.na(df$valor)]))
    )
  }
  p <- .g_calor(df, titulo, subtitulo, paleta, ordenar, anotar, mostrar_leyenda)
  if (modo == "indicadores") {
    p <- p + ggplot2::theme(
      axis.text.x = ggplot2::element_text(size = ggplot2::rel(0.75))
    )
  }
  p
}
