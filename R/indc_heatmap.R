#' Mapa de calor de indicadores
#'
#' La edición también puede ir primero, como en las demás funciones. Con una edición
#' se comparan los indicadores de un pilar, y con varias se sigue un indicador.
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
#' @family indicador
#' @examples
#' \dontrun{
#' indc_heatmap(2025, "SAL", ordenar = "por_promedio")
#' indc_heatmap(2016:2025, "SAL2", resaltar = "Puno")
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
                         mostrar_leyenda = TRUE,
                         resaltar = NULL) {

  # ---- Validaciones ----
  # Como en las demás funciones, la edición también puede ir primero:
  # indc_heatmap(2025, "EDU") o indc_heatmap(2016:2025, "EDU2").
  if (is.numeric(modo)) {
    if (length(modo) == 1L) edicion <- modo else ediciones <- modo
    modo <- if (length(modo) == 1L) "indicadores" else "tiempo"
  } else if (missing(modo) && !is.null(indicador)) {
    modo <- "tiempo"
  }
  modo    <- .elegir(modo, c("indicadores", "tiempo"))
  ordenar <- .elegir(ordenar, c("ninguno", "por_ultimo", "por_promedio"))
  paleta  <- .elegir(paleta, .paletas_continuas)

  # ---- Selección: los indicadores de un pilar o las ediciones de uno solo ----
  if (modo == "indicadores") {
    ediciones <- .una_edicion(edicion)
    pilar     <- .un_pilar(pilar, usar_codigos)
    codigos   <- .indicadores_pilar("ALL", pilar)
    titulo    <- .nombre_pilar(pilar)
  } else {
    ediciones <- .varias_ediciones(ediciones, minimo = 2L)
    codigos   <- .resolver_indicador(indicador, pilar, usar_codigos)
    titulo    <- .nombre_indicador(codigos)
  }

  # ---- Datos ----
  df <- .datos(
    tipo         = "puntaje",
    ediciones    = ediciones,
    indicador    = codigos,
    regiones     = regiones,
    usar_codigos = usar_codigos
  )
  if (modo == "indicadores") {
    df$columna <- factor(.cortar(.nombre_indicador(df$ind_cod), 14),
                         levels = .cortar(.nombre_indicador(codigos), 14))
    subtitulo  <- paste0("Puntaje por indicador, INCORE ", ediciones)
  } else {
    df$columna <- factor(df$edicion, levels = ediciones)
    subtitulo  <- paste0("Puntaje del indicador, ",
                         .con_edicion(.ediciones_con_dato(df)))
  }

  # ---- Gráfico ----
  p <- .g_calor(
    df,
    titulo       = titulo,
    subtitulo    = subtitulo,
    paleta       = paleta,
    ordenar      = ordenar,
    anotar       = anotar,
    leyenda      = mostrar_leyenda,
    resaltar     = resaltar,
    usar_codigos = usar_codigos
  )
  if (modo == "indicadores") {
    # Los nombres de los indicadores son largos.
    p <- p + ggplot2::theme(
      axis.text.x = ggplot2::element_text(size = ggplot2::rel(0.75))
    )
  }
  p
}
