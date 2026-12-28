#' Mapa de calor del puntaje general y de los pilares
#'
#' @inheritParams parametros
#' @param modo `"general"` muestra una columna por edición y `"pilares"`, una por pilar
#'   en una sola edición.
#' @param pilar En el modo `"general"`, el pilar, por código o nombre. Con `NULL` se usa
#'   el índice general.
#' @param ordenar Orden de las regiones: `"por_ultimo"` usa la última edición,
#'   `"por_promedio"`, el promedio del periodo, y `"ninguno"` es alfabético.
#' @param paleta Paleta de colores continua.
#' @param anotar Si es `TRUE`, escribe el puntaje en cada celda.
#' @return Un gráfico de ggplot2.
#' @family general
#' @examples
#' \dontrun{
#' general_heatmap(2016:2025, anotar = TRUE)
#' general_heatmap(2025, modo = "pilares", resaltar = "Cusco")
#' }
#' @export
general_heatmap <- function(ediciones = NULL,
                            regiones = "ALL",
                            usar_codigos = TRUE,
                            ordenar = c("por_ultimo", "por_promedio",
                                        "ninguno"),
                            paleta = c("incorer", "blues", "greens", "viridis",
                                       "cividis", "magma", "divergente"),
                            anotar = FALSE,
                            mostrar_leyenda = TRUE,
                            modo = c("general", "pilares"),
                            pilar = NULL,
                            resaltar = NULL) {

  # ---- Validaciones ----
  modo    <- .elegir(modo, c("general", "pilares"))
  ordenar <- .elegir(ordenar, c("por_ultimo", "por_promedio", "ninguno"))
  paleta  <- .elegir(paleta, .paletas_continuas)

  # ---- Datos: una columna por edición o por pilar ----
  if (modo == "general") {
    ediciones <- .varias_ediciones(ediciones, minimo = 2L)
    pilar     <- .pilar_o_general(pilar, usar_codigos)
    titulo    <- .nombre_pilar(pilar)
    medida    <- if (pilar == "GEN") "Puntaje general" else "Puntaje del pilar"
    subtitulo <- paste0(medida, ", ", .con_edicion(ediciones))
  } else {
    ediciones <- .una_edicion(ediciones)
    pilar     <- .pilares
    titulo    <- .nombre_pilar("GEN")
    subtitulo <- paste0("Puntaje por pilar, INCORE ", ediciones)
    # Sin una última edición, el orden es el del promedio de los pilares.
    if (ordenar == "por_ultimo") ordenar <- "por_promedio"
  }
  df <- .datos(
    tipo         = "puntaje",
    ediciones    = ediciones,
    pilar        = pilar,
    indicador    = "GEN",
    regiones     = regiones,
    usar_codigos = usar_codigos
  )
  df$columna <- if (modo == "general") {
    factor(df$edicion, levels = ediciones)
  } else {
    factor(.cortar(.nombre_pilar(df$pilar_cod), 14),
           levels = .cortar(.nombre_pilar(.pilares), 14))
  }

  # ---- Gráfico ----
  .g_calor(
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
}
