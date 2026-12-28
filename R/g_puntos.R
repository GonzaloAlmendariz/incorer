# Dispersión por categorías. Lo comparten las familias general_, indc_ y valor_.
.g_puntos <- function(df, titulo, subtitulo, nota, paleta, resaltar,
                      usar_codigos, promedio = NULL, ancho = 0.08, alto = 0,
                      leyenda = TRUE, libre = FALSE) {

  # ---- Datos y colores ----
  df <- .un_valor(df)
  regiones <- sort(unique(as.character(df$region)))
  resaltadas <- .resaltadas(resaltar, regiones, usar_codigos)
  colores <- .color_region(regiones, paleta, resaltadas)
  visibles <- if (length(resaltadas)) resaltadas else if (paleta != "incorer") regiones
  df$frente <- df$region %in% resaltadas
  if (!is.null(promedio)) {
    subtitulo <- paste0(subtitulo, ". Rombo: promedio de las regiones")
  }

  # ---- Puntos: los resaltados van encima ----
  p <- ggplot2::ggplot(df, ggplot2::aes(.data$valor, .data$categoria)) +
    ggplot2::geom_point(
      data = df[!df$frente, ], ggplot2::aes(colour = .data$region),
      position = ggplot2::position_jitter(width = alto, height = ancho,
                                          seed = 1),
      size = 2.8, alpha = if (length(resaltadas)) 0.75 else 0.6, stroke = 0
    )
  if (any(df$frente)) {
    p <- p + ggplot2::geom_point(
      data = df[df$frente, ], ggplot2::aes(fill = .data$region), size = 4,
      shape = 21, colour = "white", stroke = 0.8
    ) +
      ggplot2::scale_fill_manual(values = colores, breaks = visibles,
                                 name = NULL, guide = if (isTRUE(leyenda)) {
                                   "legend"
                                 } else {
                                   "none"
                                 })
  }

  # ---- Promedio de las regiones ----
  if (!is.null(promedio)) {
    medias <- dplyr::summarise(df, valor = mean(.data$valor),
                               .by = c("categoria"))
    p <- p + ggplot2::geom_point(
      data = medias, shape = promedio$shape, size = promedio$size,
      colour = promedio$color, fill = promedio$fill, stroke = 0.7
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
    ggplot2::scale_colour_manual(
      values = colores, breaks = visibles, name = NULL,
      guide = if (length(visibles) && !length(resaltadas) && isTRUE(leyenda)) {
        "legend"
      } else {
        "none"
      }
    ) +
    ggplot2::labs(title = .cortar(titulo, 60), subtitle = .cortar(subtitulo),
                  x = if (libre) NULL else .eje_puntaje, y = NULL,
                  caption = nota)
}
