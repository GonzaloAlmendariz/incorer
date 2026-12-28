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
#' @family indicador
#' @examples
#' \dontrun{
#' valor_ridgeline("EDU2", 2016:2025)
#' }
#' @export
valor_ridgeline <- function(indicador = NULL,
                            ediciones = NULL,
                            regiones = "ALL",
                            usar_codigos = TRUE,
                            incluir_peru = FALSE,
                            paleta = c("incorer", "ipe", "okabe_ito",
                                       "viridis"),
                            scale = 1.1,
                            rel_min_height = 0.001,
                            mostrar_leyenda = FALSE) {

  # ---- Validaciones ----
  .requiere("ggridges", "dibujar curvas por edición")
  ind       <- .un_indicador(indicador, usar_codigos)
  ediciones <- .varias_ediciones(ediciones, minimo = 2L)
  paleta    <- .elegir(paleta, .paletas_discretas)

  # ---- Datos: las ediciones con al menos tres regiones ----
  df <- .datos(
    tipo         = "valor",
    ediciones    = ediciones,
    indicador    = ind,
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru
  ) |>
    .un_valor() |>
    dplyr::filter(dplyr::n() >= 3, .by = "edicion") |>
    dplyr::mutate(edicion_f = factor(.data$edicion))
  if (!nrow(df)) {
    stop("Se necesitan al menos tres regiones con datos por edición.",
         call. = FALSE)
  }

  # ---- Colores: con la paleta "incorer" se destaca la última edición ----
  niveles <- levels(df$edicion_f)
  colores <- if (paleta == "incorer") {
    c(rep(.color[["dato_fondo"]], length(niveles) - 1), .color[["dato"]])
  } else {
    .colores_discretos(length(niveles), paleta)
  }
  con_leyenda <- isTRUE(mostrar_leyenda) && paleta != "incorer"

  # ---- Suavizado común: el promedio del de cada edición ----
  con_dato  <- df[!is.na(df$valor), ]
  suavizado <- mean(tapply(con_dato$valor, con_dato$edicion, stats::bw.nrd0))

  # ---- Gráfico ----
  ggplot2::ggplot(df, ggplot2::aes(.data$valor, .data$edicion_f,
                                   fill = .data$edicion_f)) +
    ggridges::geom_density_ridges(
      scale = scale, rel_min_height = rel_min_height, bandwidth = suavizado,
      colour = .color[["dato_fuerte"]], linewidth = 0.5, alpha = 0.92
    ) +
    ggplot2::scale_fill_manual(values = stats::setNames(colores, niveles),
                               name = "Edición") +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.1, 1.2))) +
    ggplot2::labs(
      title    = .cortar(.nombre_indicador(ind), 60),
      subtitle = .cortar(paste0(.unidad_de(df), ", ",
                                .con_edicion(as.integer(niveles)))),
      x = NULL, y = NULL,
      caption  = .nota_fuente(df)
    ) +
    tema_incore() +
    ggplot2::theme(legend.position = if (con_leyenda) "top" else "none")
}
