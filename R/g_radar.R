# Radar. Lo comparten las familias general_, indc_ y valor_.
.auto3 <- function(df) {
  orden <- .orden_por_promedio(df)
  n     <- length(orden)
  if (n < 3) {
    stop("Se necesitan al menos tres regiones para la selección automática.",
         call. = FALSE)
  }
  elegidas <- rev(orden)[c(n, ceiling(n / 2), 1)]
  message("Regiones elegidas por su promedio (mayor, central y menor): ",
          paste(elegidas, collapse = ", "), ".")
  elegidas
}

.g_radar <- function(df, ejes, titulo, subtitulo, paleta, alpha, puntos,
                     max_regiones, pedidas = NULL, usar_codigos = TRUE) {
  # ---- Validaciones ----
  df   <- .un_valor(df)
  ejes <- ejes[names(ejes) %in% df$eje]
  k <- length(ejes)
  if (k < 3) {
    stop("El radar necesita al menos tres ejes con datos. Para uno o dos ",
         "indicadores conviene un gráfico de barras.", call. = FALSE)
  }
  # De mayor a menor promedio, el mismo orden que usan las series.
  regiones <- .orden_por_promedio(df)
  if (length(regiones) > max_regiones) {
    warning("El radar tiene ", length(regiones), " regiones. Con más de ",
            max_regiones, " las líneas se superponen.", call. = FALSE)
  }
  incompletas <- names(which(table(df$region) < k))
  if (length(incompletas)) {
    message("Faltan datos en algún eje para: ",
            paste(incompletas, collapse = ", "), ".")
  }

  # ---- Posición: el primer eje va arriba y los demás siguen el reloj ----
  angulo <- stats::setNames(pi / 2 - 2 * pi * (seq_len(k) - 1) / k, names(ejes))
  punto <- function(eje, radio) {
    data.frame(x = radio * cos(angulo[eje]), y = radio * sin(angulo[eje]))
  }
  df <- df[c("region", "eje", "valor")] |>
    cbind(punto(df$eje, df$valor)) |>
    dplyr::mutate(region = factor(.data$region, levels = regiones)) |>
    dplyr::arrange(.data$region, match(.data$eje, names(ejes)))

  # ---- Malla, rayos y rótulos ----
  malla <- do.call(rbind, lapply(seq(2, 10, 2), function(r) {
    cbind(nivel = r, punto(names(ejes), r))
  }))
  rayos <- punto(names(ejes), 10)
  rotulos <- cbind(punto(names(ejes), 10.8), texto = unname(ejes))
  colores <- .colores_series(regiones, paleta, pedidas, usar_codigos)

  # ---- Gráfico ----
  p <- ggplot2::ggplot() +
    ggplot2::geom_polygon(
      data = malla, ggplot2::aes(.data$x, .data$y, group = .data$nivel),
      fill = NA, colour = .color[["tenue"]], linewidth = 0.35
    ) +
    ggplot2::geom_segment(
      data = rayos, ggplot2::aes(x = 0, y = 0, xend = .data$x, yend = .data$y),
      colour = .color[["tenue"]], linewidth = 0.4
    ) +
    ggplot2::geom_polygon(
      data = df, ggplot2::aes(.data$x, .data$y, fill = .data$region,
                              colour = .data$region),
      alpha = alpha, linewidth = 1.1, linejoin = "round"
    )
  if (isTRUE(puntos)) {
    p <- p + ggplot2::geom_point(
      data = df, ggplot2::aes(.data$x, .data$y, fill = .data$region),
      shape = 21, colour = "white", stroke = 0.7, size = 3, show.legend = FALSE
    )
  }
  p +
    .g_repel(
      data = data.frame(nivel = seq(2, 10, 2)),
      ggplot2::aes(x = 0.25, y = .data$nivel, label = .data$nivel),
      size = 2.9, hjust = 0, vjust = 1.2, colour = .color[["tinta3"]],
      bg.colour = "white", bg.r = 0.2, force = 0, seed = 1
    ) +
    .g_texto(
      data = rotulos,
      ggplot2::aes(.data$x, .data$y, label = .data$texto,
                   hjust = ifelse(abs(.data$x) < 0.5, 0.5,
                                  ifelse(.data$x > 0, 0, 1)),
                   vjust = ifelse(abs(.data$x) >= 0.5, 0.5,
                                  ifelse(.data$y > 0, 0, 1))),
      size = 3.5, fontface = "bold", lineheight = 0.95,
      colour = .color[["tinta"]]
    ) +
    ggplot2::coord_equal(
      clip = "off", ylim = c(-11.8, 11.8),
      xlim = if (max(nchar(ejes)) > 6) c(-17, 17) else c(-12.5, 12.5)
    ) +
    ggplot2::scale_colour_manual(values = colores, name = NULL) +
    ggplot2::scale_fill_manual(values = colores, name = NULL) +
    ggplot2::labs(title = .cortar(titulo, 60), subtitle = .cortar(subtitulo),
                  x = NULL, y = NULL, caption = .fuente_ipe()) +
    tema_incore() +
    ggplot2::theme(panel.grid.major = ggplot2::element_blank(),
                   axis.text = ggplot2::element_blank())
}
