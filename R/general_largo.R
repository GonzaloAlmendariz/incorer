#' Evolución del puntaje general o de los pilares
#'
#' Con la paleta `"incorer"` y más de siete regiones, el gráfico deja las líneas
#' en gris y destaca la primera y la última. El argumento `resaltar` permite
#' elegir otras.
#'
#' @inheritParams parametros
#' @param modo `"general"` muestra el índice y `"pilares"`, un panel por pilar.
#' @param pilares Pilares que se incluyen con `modo = "pilares"`. Con `NULL` se
#'   incluyen los seis.
#' @return Un gráfico de ggplot2.
#' @family general
#' @examples
#' \dontrun{
#' general_largo(2016:2025, resaltar = c("Moquegua", "Cusco"))
#' general_largo(2020:2025, regiones = c("AQP", "CUS"), modo = "pilares")
#' }
#' @export
general_largo <- function(ediciones = NULL,
                          regiones = "ALL",
                          usar_codigos = TRUE,
                          modo = c("general", "pilares"),
                          pilares = NULL,
                          paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                          mostrar_puntos = TRUE,
                          resaltar = NULL) {

  # ---- Validaciones ----
  ediciones <- .varias_ediciones(ediciones, minimo = 2L)
  modo      <- .elegir(modo, c("general", "pilares"))
  paleta    <- .elegir(paleta, .paletas_discretas)
  pilares   <- if (modo == "general") "GEN" else .elegir_pilares(pilares, usar_codigos)

  # ---- Datos ----
  df <- .datos(
    tipo         = "puntaje",
    ediciones    = ediciones,
    pilar        = pilares,
    indicador    = "GEN",
    regiones     = regiones,
    usar_codigos = usar_codigos
  )
  # Con varios pilares, un panel para cada uno.
  if (modo == "pilares") {
    df <- dplyr::mutate(df, panel = factor(.nombre_pilar(.data$pilar_cod),
                                           .nombre_pilar(pilares)))
  }

  # ---- Gráfico ----
  medida <- if (modo == "general") "Puntaje general" else "Puntaje por pilar"
  .g_largo(
    df,
    ediciones    = ediciones,
    titulo       = .nombre_pilar("GEN"),
    subtitulo    = paste0(medida, ", ", .con_edicion(ediciones)),
    nota         = .fuente_ipe(),
    paleta       = paleta,
    puntos       = mostrar_puntos,
    resaltar     = resaltar,
    usar_codigos = usar_codigos,
    pedidas      = regiones,
    eje          = .eje_puntaje
  )
}
