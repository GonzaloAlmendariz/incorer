# Mapa de calor. Lo comparten las familias general_, indc_ y valor_.
.ordenar_regiones <- function(df, ordenar) {
  df <- .un_valor(df)
  if (ordenar == "ninguno") {
    # Orden alfabético en español, sin separar las tildes.
    nombres <- unique(as.character(df$region))
    return(nombres[order(.simplificar(nombres))])
  }
  if (ordenar == "por_ultimo") {
    ultima <- utils::tail(levels(droplevels(df$columna)), 1)
    df     <- dplyr::filter(df, .data$columna == ultima)
  }
  .orden_por_promedio(df)
}

.g_calor <- function(df, titulo, subtitulo, paleta, ordenar, anotar, leyenda,
                     resaltar = NULL, usar_codigos = TRUE) {
  # ---- Orden de las regiones, de arriba hacia abajo ----
  orden <- union(.ordenar_regiones(df, ordenar), unique(df$region))
  df$region  <- factor(df$region, levels = rev(orden))
  resaltadas <- .resaltadas(resaltar, orden, usar_codigos)
  limites    <- c(0, 10)

  # ---- Celdas ----
  p <- ggplot2::ggplot(df, ggplot2::aes(.data$columna, .data$region,
                                        fill = .data$valor)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.9) +
    .escala_continua(paleta, limites, .eje_puntaje)
  if (isTRUE(anotar)) {
    datos <- .un_valor(df)
    p <- p + .g_texto(
      data = datos,
      ggplot2::aes(label = sprintf("%.1f", .data$valor)),
      colour = .texto_sobre(datos$valor, paleta, limites), size = 3.1
    )
  }

  # ---- Recuadro de las regiones resaltadas ----
  if (length(resaltadas)) {
    p <- p + ggplot2::annotate(
      "rect", xmin = 0.5, xmax = dplyr::n_distinct(df$columna) + 0.5,
      ymin = match(resaltadas, levels(df$region)) - 0.5,
      ymax = match(resaltadas, levels(df$region)) + 0.5,
      fill = NA, colour = .color[["tinta"]], linewidth = 0.9
    )
  }
  p +
    ggplot2::scale_x_discrete(position = "top", expand = c(0, 0)) +
    ggplot2::labs(title = .cortar(titulo, 60), subtitle = .cortar(subtitulo),
                  x = NULL, y = NULL, caption = .fuente_ipe()) +
    tema_incore() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      legend.position = if (isTRUE(leyenda)) "top" else "none"
    )
}
