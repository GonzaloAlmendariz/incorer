#' Distribución de un indicador en varias ediciones
#'
#' Dibuja una curva de densidad por edición con los valores de las regiones, en
#' la unidad original del indicador.
#'
#' @inheritParams parametros
#' @param scale Altura de las curvas. Con valores mayores que 1, se superponen.
#' @param rel_min_height Altura relativa mínima. Las partes más bajas de cada
#'   curva se recortan.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' valor_ridgeline("EDU2", 2016:2025)
#' }
#' @export
valor_ridgeline <- function(indicador,
                            ediciones,
                            regiones = "ALL",
                            usar_codigos = TRUE,
                            incluir_peru = FALSE,
                            paleta = c("incorer", "ipe", "okabe_ito",
                                       "viridis"),
                            scale = 1.1,
                            rel_min_height = 0.001,
                            mostrar_leyenda = FALSE) {
  .requiere("ggridges", "dibujar curvas por edición")
  if (missing(indicador)) indicador <- NULL
  paleta <- .elegir(paleta, .paletas_discretas)
  ediciones <- .varias_ediciones(ediciones, 2L)
  ind <- .un_indicador(indicador, usar_codigos)
  df <- .un_valor(.datos("valor", ediciones, NULL, ind, regiones, usar_codigos,
                         incluir_peru))
  casos <- table(df$edicion)
  suficientes <- names(casos)[casos >= 3]
  if (!length(suficientes)) {
    stop("Se necesitan al menos tres regiones con datos por edición.",
         call. = FALSE)
  }
  df <- df[df$edicion %in% suficientes, ]
  df$edicion_f <- factor(df$edicion)
  niveles <- levels(df$edicion_f)
  colores <- if (paleta == "incorer") {
    c(rep("#DDE2FC", length(niveles) - 1), .color[["azul"]])
  } else {
    .colores_discretos(length(niveles), paleta)
  }

  ggplot2::ggplot(df, ggplot2::aes(.data$valor, .data$edicion_f,
                                   fill = .data$edicion_f)) +
    ggridges::geom_density_ridges(
      scale = scale, rel_min_height = rel_min_height,
      colour = .color[["oscuro"]], linewidth = 0.5, alpha = 0.92
    ) +
    ggplot2::scale_fill_manual(values = stats::setNames(colores, niveles),
                               name = "Edición") +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.1, 1.2))) +
    ggplot2::labs(
      title = .cortar(.nombre_indicador(ind), 60),
      subtitle = .cortar(paste0(.unidad_de(df), ", ",
                                .con_edicion(as.integer(niveles)))),
      x = NULL, y = NULL, caption = .nota_fuente(df)
    ) +
    tema_incore() +
    ggplot2::theme(legend.position = if (
      isTRUE(mostrar_leyenda) && paleta != "incorer"
    ) "top" else "none")
}
