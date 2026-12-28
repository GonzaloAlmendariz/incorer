#' Distribución de los puntajes por pilar
#'
#' @inheritParams parametros
#' @param modo `"pilares"` muestra un diagrama por pilar y `"general"`, el del
#'   índice.
#' @param tipo `"boxplot"` (diagrama de caja) o `"violin"`.
#' @param jitter Si es `TRUE`, agrega un punto por región.
#' @param paleta Paleta de colores. Con `"incorer"` se usa un solo color.
#' @param linea_promedio Si es `TRUE`, marca el promedio de las regiones.
#' @return Un gráfico de ggplot2.
#' @family general
#' @examples
#' \dontrun{
#' general_distribucion(2025, jitter = TRUE)
#' }
#' @export
general_distribucion <- function(edicion = NULL,
                                 modo = c("pilares", "general"),
                                 regiones = "ALL",
                                 usar_codigos = TRUE,
                                 tipo = c("boxplot", "violin"),
                                 jitter = FALSE,
                                 paleta = c("incorer", "blues", "viridis",
                                            "cividis"),
                                 linea_promedio = TRUE,
                                 mostrar_leyenda = FALSE,
                                 resaltar = NULL) {

  # ---- Validaciones ----
  edicion <- .una_edicion(edicion)
  modo    <- .elegir(modo, c("pilares", "general"))
  tipo    <- .elegir(tipo, c("boxplot", "violin"))
  paleta  <- .elegir(paleta, .paletas_continuas)
  general <- modo == "general"

  # ---- Datos: un diagrama por pilar o uno solo ----
  df <- .datos(
    tipo         = "puntaje",
    ediciones    = edicion,
    pilar        = if (general) "GEN" else .pilares,
    indicador    = "GEN",
    regiones     = regiones,
    usar_codigos = usar_codigos
  )
  df$categoria <- if (general) "Índice general" else .nombre_pilar(df$pilar_cod)

  # ---- Gráfico ----
  medida <- if (general) "Puntaje general" else "Puntaje por pilar"
  .g_distribucion(
    df,
    titulo       = .nombre_pilar("GEN"),
    subtitulo    = paste0(medida, ", INCORE ", edicion),
    nota         = .fuente_ipe(),
    tipo         = tipo,
    jitter       = jitter,
    paleta       = paleta,
    linea        = linea_promedio,
    leyenda      = mostrar_leyenda,
    resaltar     = resaltar,
    usar_codigos = usar_codigos
  )
}
