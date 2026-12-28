#' Evolución de los puestos
#'
#' Puesto de cada región en el puntaje general o en un pilar, del 1 al 25, según
#' la edición.
#'
#' @inheritParams parametros
#' @param pilar Pilar, por código o nombre. Con `NULL` se usa el índice general.
#' @param resaltar Regiones que se destacan. Con `NULL` se destacan las que más
#'   puestos subieron y bajaron entre la primera y la última edición.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_puestos(2016:2025, resaltar = c("Cusco", "Puno"))
#' }
#' @export
general_puestos <- function(ediciones = NULL, pilar = NULL, resaltar = NULL,
                            usar_codigos = TRUE) {
  ediciones <- .varias_ediciones(ediciones, minimo = 2L)
  pilar <- if (is.null(pilar)) "GEN" else .un_pilar(pilar, usar_codigos)
  df <- .datos("puntaje", ediciones, pilar, "GEN")
  df <- dplyr::mutate(df, puesto = rank(-.data$valor, ties.method = "min"),
                      .by = "edicion")
  extremos <- df[df$edicion == max(ediciones), c("region", "puesto")]
  inicio <- df[df$edicion == min(ediciones), ]
  extremos$subida <- inicio$puesto[match(extremos$region, inicio$region)] -
    extremos$puesto
  resaltadas <- if (is.null(resaltar)) {
    unique(c(extremos$region[which.max(extremos$subida)],
             extremos$region[which.min(extremos$subida)]))
  } else {
    .resaltadas(resaltar, extremos$region, usar_codigos)
  }
  colores <- .color_region(extremos$region, "incorer", resaltadas)
  df$frente <- df$region %in% resaltadas
  df <- df[order(df$frente), ]
  df$region <- factor(df$region, unique(df$region))
  lado <- function(edicion) df[df$edicion == edicion, ]
  rotulos <- function(datos, columna, mover, ajuste) {
    datos$rotulo <- datos[[columna]]
    .g_texto_dentro(
      data = datos,
      ggplot2::aes(label = .data$rotulo,
                   fontface = ifelse(.data$frente, "bold", "plain")),
      nudge_x = mover, hjust = ajuste, size = 3.2, colour = .color[["tinta"]]
    )
  }
  paso <- diff(range(ediciones)) * 0.022
  ggplot2::ggplot(df, ggplot2::aes(.data$edicion, .data$puesto,
                                   colour = .data$region,
                                   group = .data$region)) +
    ggplot2::geom_line(ggplot2::aes(linewidth = .data$frente)) +
    ggplot2::geom_point(ggplot2::aes(size = .data$frente)) +
    rotulos(lado(min(ediciones)), "puesto", -paso, 1) +
    rotulos(lado(max(ediciones)), "puesto", 2 * paso, 1) +
    rotulos(lado(max(ediciones)), "region", 2.7 * paso, 0) +
    ggplot2::scale_colour_manual(values = colores, guide = "none") +
    ggplot2::scale_linewidth_manual(values = c(`FALSE` = 0.45, `TRUE` = 1.5),
                                    guide = "none") +
    ggplot2::scale_size_manual(values = c(`FALSE` = 0.9, `TRUE` = 3),
                               guide = "none") +
    ggplot2::scale_y_reverse(breaks = NULL) +
    ggplot2::scale_x_continuous(breaks = ediciones, position = "top",
                                expand = ggplot2::expansion(mult = c(0.06, 0.24))) +
    ggplot2::labs(
      title = .nombre_pilar(pilar),
      subtitle = paste0(
        if (pilar == "GEN") "Puesto en el puntaje general" else
          "Puesto en el puntaje del pilar",
        ", ", .con_edicion(ediciones)
      ),
      x = NULL, y = NULL, caption = .fuente_ipe()
    ) +
    tema_incore() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}
