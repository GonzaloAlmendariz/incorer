# Distribución. Lo comparten las familias general_, indc_ y valor_.
.g_distribucion <- function(df, titulo, subtitulo, nota, tipo, jitter, paleta,
                            linea, leyenda, resaltar = NULL,
                            usar_codigos = TRUE, libre = FALSE) {

  # ---- Validaciones ----
  df <- .un_valor(df)
  n  <- length(unique(df$region))
  if (n < 5) {
    warning("La selección tiene ", n, if (n == 1) " región" else " regiones",
            ". Con tan pocos casos la distribución no es informativa.",
            call. = FALSE)
    # La curva de un violín no se puede calcular con uno o dos datos.
    if (n < 3) tipo <- "boxplot"
  }

  # ---- Orden de las categorías por su mediana ----
  medianas <- df |>
    dplyr::summarise(valor = stats::median(.data$valor), .by = "categoria") |>
    dplyr::arrange(.data$valor)
  niveles <- as.character(medianas$categoria)
  if (!libre) df$categoria <- factor(df$categoria, levels = niveles)

  colores <- if (paleta == "incorer") {
    rep(.color[["dato_fondo"]], length(niveles))
  } else {
    grDevices::colorRampPalette(.colores_continuos(paleta))(length(niveles))
  }
  names(colores) <- niveles

  # ---- Diagrama ----
  geom <- if (tipo == "boxplot") {
    ggplot2::geom_boxplot(width = 0.55, linewidth = 0.5,
                          colour = .color[["dato_fuerte"]],
                          outlier.shape = if (isTRUE(jitter)) NA else 19,
                          outlier.size = 1.6)
  } else {
    ggplot2::geom_violin(width = 0.9, linewidth = 0.5,
                         colour = .color[["dato_fuerte"]])
  }
  p <- ggplot2::ggplot(df, ggplot2::aes(.data$valor, .data$categoria,
                                        fill = .data$categoria)) +
    geom
  if (isTRUE(jitter)) {
    p <- p + ggplot2::geom_point(
      position = ggplot2::position_jitter(width = 0, height = 0.12, seed = 1),
      size = 1.9, alpha = 0.55, colour = .color[["tinta"]], stroke = 0
    )
  }

  # ---- Promedio de las regiones ----
  if (isTRUE(linea)) {
    medias <- dplyr::summarise(df, valor = mean(.data$valor),
                               .by = if (libre) "panel" else character(0))
    p <- p + ggplot2::geom_segment(
      data = medias, inherit.aes = FALSE,
      ggplot2::aes(x = .data$valor, xend = .data$valor), y = -Inf,
      yend = Inf, linetype = "42", linewidth = 0.6,
      colour = .color[["tinta"]]
    )
    subtitulo <- paste0(subtitulo, ". Línea punteada: promedio de las regiones")
  }

  # ---- Regiones resaltadas: un punto y su nombre en la leyenda ----
  resaltadas <- .resaltadas(resaltar, unique(as.character(df$region)), usar_codigos)
  if (length(resaltadas)) {
    p <- p +
      ggplot2::geom_point(
        data = dplyr::filter(df, .data$region %in% resaltadas),
        ggplot2::aes(colour = factor(.data$region, resaltadas)), size = 3.4
      ) +
      ggplot2::scale_colour_manual(
        values = .color_region(resaltadas, "incorer", resaltadas), name = NULL
      )
  }

  # ---- Ejes ----
  p <- if (libre) {
    p + .paneles_libres(df)
  } else {
    p + ggplot2::scale_x_continuous(limits = c(0, 10), breaks = seq(0, 10, 2)) +
      tema_incore()
  }
  p +
    ggplot2::scale_fill_manual(values = colores, name = NULL) +
    ggplot2::labs(title = .cortar(titulo, 60), subtitle = .cortar(subtitulo),
                  x = if (libre) NULL else .eje_puntaje, y = NULL,
                  caption = nota) +
    ggplot2::guides(
      fill = if (isTRUE(leyenda) && paleta != "incorer") "legend" else "none"
    ) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}
