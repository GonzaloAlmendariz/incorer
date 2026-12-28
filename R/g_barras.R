# Barras. Lo comparten las familias general_, indc_ y valor_.
.g_barras <- function(df, titulo, subtitulo, nota, paleta, leyenda, resaltar,
                      usar_codigos, limites = NULL, eje = NULL) {
  .sin_dato(df)

  # ---- Orden de las regiones ----
  df <- .un_valor(df) |>
    dplyr::mutate(region = stats::reorder(.data$region, .data$valor))
  niveles    <- levels(df$region)
  resaltadas <- .resaltadas(resaltar, niveles, usar_codigos)
  if (length(resaltadas)) resaltadas <- rev(niveles[niveles %in% resaltadas])

  # ---- Colores ----
  colores <- if (length(resaltadas)) {
    base <- .color_region(niveles, "incorer", resaltadas)
    base[] <- .color[["dato_suave"]]
    if ("Perú" %in% niveles) base[["Perú"]] <- .color[["tinta"]]
    base[resaltadas] <- .color[["elegida"]]
    base
  } else {
    .color_region(niveles, paleta)
  }
  con_leyenda <- isTRUE(leyenda) && paleta != "incorer" && !length(resaltadas)

  # ---- Gráfico ----
  ggplot2::ggplot(df, ggplot2::aes(.data$valor, .data$region,
                                   fill = .data$region)) +
    ggplot2::geom_col(width = 0.72, show.legend = con_leyenda) +
    .g_texto_dentro(
      ggplot2::aes(label = .data$texto,
                   fontface = .letra_resaltada(.data$region, resaltadas),
                   hjust = ifelse(.data$valor < 0, 1.15, -0.2)),
      size = 3.2, colour = .color[["tinta"]]
    ) +
    ggplot2::scale_fill_manual(values = colores, name = "Región") +
    ggplot2::scale_x_continuous(
      limits = limites,
      breaks = if (is.null(limites)) ggplot2::waiver() else seq(0, 10, 2),
      labels = .marca_eje,
      expand = ggplot2::expansion(mult = c(
        if (any(df$valor < 0)) 0.12 else 0,
        if (is.null(limites)) 0.14 else 0.05
      ))
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(title = .cortar(titulo, 60), subtitle = .cortar(subtitulo),
                  x = eje, y = NULL, caption = nota) +
    tema_incore() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}
