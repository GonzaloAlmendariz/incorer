#' Evolución de dos indicadores
#'
#' Promedio simple de las regiones seleccionadas en cada edición. Cada indicador
#' ocupa un panel con su propia escala, para no sugerir una relación que dependa
#' de cómo se ajusten dos ejes.
#'
#' @inheritParams bivalor_dispersion
#' @param ediciones Ediciones del INCORE, por ejemplo `2016:2025`. Si se omiten,
#'   se usan todas las de la base.
#' @param col_x,col_y Colores de cada indicador.
#' @return Un gráfico de ggplot2.
#' @family bivalor
#' @examples
#' \dontrun{
#' bivalor_largo(2016:2025, "EDU2", "EDU3", regiones = "gr_sur")
#' }
#' @export
bivalor_largo <- function(ediciones = NULL,
                          ind_x = NULL,
                          ind_y = NULL,
                          regiones = "ALL",
                          usar_codigos = TRUE,
                          incluir_peru = FALSE,
                          col_x = "#2C7774",
                          col_y = "#A86400") {

  # ---- Validaciones y datos ----
  ediciones <- .varias_ediciones(ediciones, minimo = 2L)
  par <- .par_indicadores(ediciones, ind_x, ind_y, regiones, usar_codigos,
                          incluir_peru)
  df       <- .un_valor(par$datos)
  regiones <- unique(df$region)

  # ---- Rótulo de cada panel, con el nombre y la unidad ----
  codigos  <- c(par$x, par$y)
  nombres  <- .nombre_indicador(codigos)
  unidades <- df$unidad[match(codigos, df$ind_cod)]
  rotulos  <- .cortar(
    paste0(nombres, " (", .minuscula(.unidad_corta(unidades)), ")"), 80
  )

  # ---- Promedio simple de las regiones en cada edición ----
  medias <- df |>
    dplyr::summarise(valor = mean(.data$valor), .by = c("ind_cod", "edicion")) |>
    dplyr::mutate(
      orden = match(.data$ind_cod, codigos),
      panel = factor(rotulos[.data$orden], levels = rotulos),
      texto = .formato_valor(.data$valor, unidades[.data$orden])
    ) |>
    dplyr::arrange(.data$panel, .data$edicion) |>
    # El dato va encima de la línea en los máximos y debajo en los mínimos.
    dplyr::mutate(lado = .lado_rotulo(.data$valor), .by = "panel")

  # ---- Gráfico ----
  quienes <- if (length(regiones) == 1) regiones else
    paste("Promedio simple de", length(regiones), "regiones")
  ggplot2::ggplot(medias, ggplot2::aes(.data$edicion, .data$valor,
                                       colour = .data$panel)) +
    ggplot2::geom_line(linewidth = 1.1) +
    ggplot2::geom_point(size = 2.6) +
    .g_texto(
      ggplot2::aes(label = .data$texto,
                   vjust = ifelse(.data$lado > 0, -0.9, 1.9)),
      size = 3.1, colour = .color[["tinta"]]
    ) +
    ggplot2::facet_wrap(~panel, ncol = 1, scales = "free_y") +
    ggplot2::scale_colour_manual(
      values = stats::setNames(c(col_x, col_y), rotulos), guide = "none"
    ) +
    ggplot2::scale_x_continuous(breaks = ediciones) +
    ggplot2::scale_y_continuous(
      labels = .marca_eje,
      expand = ggplot2::expansion(mult = c(0.2, 0.2))
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title    = .cortar(paste(nombres[1], "y", .minuscula(nombres[2])), 60),
      subtitle = paste0(quienes, ", ",
                        .con_edicion(sort(unique(medias$edicion)))),
      x = NULL, y = NULL,
      caption  = .nota_fuente(df)
    ) +
    tema_incore()
}
