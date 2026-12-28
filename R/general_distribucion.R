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
                                 mostrar_leyenda = FALSE) {
  edicion <- .una_edicion(edicion)
  modo <- .elegir(modo, c("pilares", "general"))
  tipo <- .elegir(tipo, c("boxplot", "violin"))
  paleta <- .elegir(paleta, .paletas_continuas)
  general <- modo == "general"
  df <- .datos("puntaje", edicion, if (general) "GEN" else .pilares, "GEN",
               regiones, usar_codigos)
  df$categoria <- if (general) "Índice general" else .nombre_pilar(df$pilar_cod)
  .g_distribucion(
    df, "Índice de Competitividad Regional",
    paste0(if (general) "Puntaje general" else "Puntaje por pilar",
           ", INCORE ", edicion),
    .fuente_ipe(), tipo, jitter, paleta, linea_promedio, mostrar_leyenda
  )
}
