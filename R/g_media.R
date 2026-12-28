# Distancia al promedio. Lo comparten las familias general_, indc_ y valor_.
.esquemas <- c("binario", "divergente", "semaforo", "region", "monocromo")

.g_media <- function(df, promedio, titulo, subtitulo, nota, esquema,
                     color_arriba, color_abajo, paleta_region, color_mono,
                     leyenda, resaltar = NULL, usar_codigos = TRUE,
                     unidad = .puntaje) {
  .sin_dato(df)

  # ---- Distancia al promedio ----
  df <- .un_valor(df) |>
    dplyr::mutate(
      region = stats::reorder(.data$region, .data$valor),
      dif    = .data$valor - promedio$valor
    )
  resaltadas <- .resaltadas(resaltar, levels(df$region), usar_codigos)
  df$frente  <- !length(resaltadas) | df$region %in% resaltadas
  puntaje    <- unidad == .puntaje

  # ---- Color según el esquema ----
  if (esquema == "binario") {
    grupos   <- c("Igual o mayor que el promedio", "Menor que el promedio")
    df$color <- ifelse(df$dif < 0, grupos[2], grupos[1])
    escala   <- ggplot2::scale_colour_manual(
      values = stats::setNames(c(color_arriba, color_abajo), grupos), name = NULL
    )
  } else if (esquema == "divergente") {
    df$color <- df$dif
    tope     <- max(abs(df$dif), 0.01)
    escala   <- ggplot2::scale_colour_gradient2(
      low = color_abajo, mid = "grey75", high = color_arriba,
      limits = c(-tope, tope), name = "Diferencia con el promedio",
      guide = ggplot2::guide_colourbar(theme = ggplot2::theme(
        legend.key.width      = ggplot2::unit(120, "pt"),
        legend.key.height     = ggplot2::unit(8, "pt"),
        legend.title.position = "top"
      ))
    )
  } else if (esquema == "semaforo") {
    # En la unidad original, el margen es un cuarto de la desviación estándar.
    margen <- if (puntaje) 0.25 else signif(stats::sd(df$valor) / 4, 2)
    bandas <- c(paste("Más de", margen, "por debajo"),
                paste("Hasta", margen, "de diferencia"),
                paste("Más de", margen, "por encima"))
    df$color <- dplyr::case_when(
      df$dif < -margen ~ bandas[1],
      df$dif > margen  ~ bandas[3],
      TRUE             ~ bandas[2]
    ) |>
      factor(levels = bandas)
    escala <- ggplot2::scale_colour_manual(
      values = stats::setNames(c(color_abajo, "grey60", color_arriba), bandas),
      name = NULL
    )
  } else if (esquema == "region") {
    df$color <- df$region
    niveles  <- levels(df$region)
    escala   <- ggplot2::scale_colour_manual(
      values = stats::setNames(.colores_discretos(length(niveles), paleta_region),
                               niveles),
      name = "Región"
    )
  } else {
    df$color <- "unico"
    leyenda  <- FALSE
    escala   <- ggplot2::scale_colour_manual(values = c(unico = color_mono))
  }

  # ---- Eje: el puntaje usa números enteros ----
  eje_x <- if (puntaje) {
    limites <- .limites_puntaje(c(df$valor, promedio$valor), aire = 0.35)
    ggplot2::scale_x_continuous(limits = limites, breaks = .marcas_puntaje(limites))
  } else {
    ggplot2::scale_x_continuous(labels = .marca_eje,
                                expand = ggplot2::expansion(mult = 0.12))
  }
  valor_promedio <- if (puntaje) sprintf("%.2f", promedio$valor) else
    .formato_valor(promedio$valor, unidad)

  # ---- Gráfico ----
  ggplot2::ggplot(df, ggplot2::aes(.data$valor, .data$region,
                                   colour = .data$color)) +
    ggplot2::geom_vline(xintercept = promedio$valor, linetype = "42",
                        linewidth = 0.5, colour = .color[["tinta2"]]) +
    ggplot2::geom_segment(
      ggplot2::aes(x = promedio$valor, xend = .data$valor, yend = .data$region),
      linewidth = 1.1, alpha = .opacidad(df$frente)
    ) +
    .en_su_fila(ggplot2::geom_point(size = 3.4, alpha = .opacidad(df$frente)),
                filas = dplyr::n_distinct(df$region)) +
    .g_texto_dentro(
      ggplot2::aes(label = .data$texto,
                   fontface = .letra_resaltada(.data$region, resaltadas),
                   hjust = ifelse(.data$dif < 0, 1.45, -0.45)),
      size = 3.2, colour = .color[["tinta"]]
    ) +
    escala +
    eje_x +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = .cortar(titulo, 60),
      subtitle = .cortar(paste0(subtitulo, ". ", promedio$texto, ": ",
                                valor_promedio)),
      x = if (puntaje) .eje_puntaje, y = NULL, caption = nota
    ) +
    tema_incore() +
    ggplot2::theme(
      legend.position = if (isTRUE(leyenda)) "top" else "none",
      panel.grid.major.y = ggplot2::element_blank()
    )
}
