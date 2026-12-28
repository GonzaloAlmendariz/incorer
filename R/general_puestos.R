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
#' @family general
#' @family cambio
#' @examples
#' \dontrun{
#' general_puestos(2016:2025, resaltar = c("Cusco", "Puno"))
#' }
#' @export
general_puestos <- function(ediciones = NULL,
                            pilar = NULL,
                            resaltar = NULL,
                            usar_codigos = TRUE) {

  # ---- Validaciones ----
  ediciones <- .varias_ediciones(ediciones, minimo = 2L)
  pilar     <- .pilar_o_general(pilar, usar_codigos)
  primera   <- min(ediciones)
  ultima    <- max(ediciones)

  # ---- Datos: puesto de cada región en cada edición ----
  df <- .datos("puntaje", ediciones, pilar, "GEN") |>
    dplyr::mutate(puesto = rank(-.data$valor, ties.method = "min"),
                  .by = "edicion")

  # ---- Regiones resaltadas: las pedidas o las que más cambiaron ----
  cambios <- dplyr::inner_join(
    df |> dplyr::filter(.data$edicion == ultima) |>
      dplyr::select("region", fin = "puesto"),
    df |> dplyr::filter(.data$edicion == primera) |>
      dplyr::select("region", inicio = "puesto"),
    by = "region"
  ) |>
    dplyr::mutate(subida = .data$inicio - .data$fin)
  resaltadas <- if (is.null(resaltar)) {
    unique(cambios$region[c(which.max(cambios$subida), which.min(cambios$subida))])
  } else {
    .resaltadas(resaltar, cambios$region, usar_codigos)
  }

  # ---- Orden de dibujo: las resaltadas van encima ----
  df <- df |>
    dplyr::mutate(frente = .data$region %in% resaltadas) |>
    dplyr::arrange(.data$frente) |>
    dplyr::mutate(region = factor(.data$region, unique(.data$region)))
  colores <- .color_region(levels(df$region), "incorer", resaltadas)

  # ---- Rótulos: el puesto a los dos lados y la región a la derecha ----
  paso <- diff(range(ediciones)) * 0.022
  rotulos <- function(edicion, columna, mover, ajuste) {
    datos <- df[df$edicion == edicion, ]
    datos$rotulo <- datos[[columna]]
    .g_texto_dentro(
      data = datos,
      ggplot2::aes(label = .data$rotulo,
                   fontface = ifelse(.data$frente, "bold", "plain")),
      nudge_x = mover, hjust = ajuste, size = 3.2, colour = .color[["tinta"]]
    )
  }

  # ---- Gráfico ----
  medida <- if (pilar == "GEN") "Puesto en el puntaje general" else
    "Puesto en el puntaje del pilar"
  ggplot2::ggplot(df, ggplot2::aes(.data$edicion, .data$puesto,
                                   colour = .data$region,
                                   group = .data$region)) +
    ggplot2::geom_line(ggplot2::aes(linewidth = .data$frente)) +
    ggplot2::geom_point(ggplot2::aes(size = .data$frente)) +
    rotulos(primera, "puesto", -paso, 1) +
    rotulos(ultima, "puesto", 2 * paso, 1) +
    rotulos(ultima, "region", 2.7 * paso, 0) +
    ggplot2::scale_colour_manual(values = colores, guide = "none") +
    ggplot2::scale_linewidth_manual(values = c(`FALSE` = 0.45, `TRUE` = 1.5),
                                    guide = "none") +
    ggplot2::scale_size_manual(values = c(`FALSE` = 0.9, `TRUE` = 3),
                               guide = "none") +
    ggplot2::scale_y_reverse(breaks = NULL) +
    ggplot2::scale_x_continuous(breaks = ediciones, position = "top",
                                expand = ggplot2::expansion(mult = c(0.06, 0.24))) +
    ggplot2::labs(
      title    = .nombre_pilar(pilar),
      subtitle = paste0(medida, ", ", .con_edicion(ediciones)),
      x = NULL, y = NULL,
      caption  = .fuente_ipe()
    ) +
    tema_incore() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}
