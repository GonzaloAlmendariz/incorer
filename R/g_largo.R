# Evolución. Lo comparten las familias general_, indc_ y valor_.
.g_largo <- function(df, ediciones, titulo, subtitulo, nota, paleta, puntos,
                     resaltar, usar_codigos, libre = FALSE, eje = NULL,
                     por_indicador = FALSE) {
  df <- .un_valor(df)
  paneles <- if (!"panel" %in% names(df)) 1L else length(unique(df$panel))

  # ---- Orden de mayor a menor en la última edición con datos ----
  orden <- df |>
    dplyr::filter(.data$edicion == max(.data$edicion)) |>
    .orden_por_promedio()
  regiones  <- union(orden, unique(df$region))
  df$region <- factor(df$region, levels = regiones)

  # ---- Regiones resaltadas ----
  resaltadas <- .resaltadas(resaltar, regiones, usar_codigos)
  # Con más de siete regiones los colores no se distinguen.
  if (paleta == "incorer" && !length(resaltadas) && length(regiones) > 7) {
    if (paneles == 1) {
      resaltadas <- orden[c(1, length(orden))]
    } else {
      message("Con más de siete regiones, `resaltar` permite destacar algunas. ",
              "Por ejemplo, resaltar = \"", orden[1], "\".")
      resaltadas <- NULL
    }
  }

  # ---- Colores ----
  if (length(resaltadas)) {
    colores <- .color_region(regiones, "incorer", resaltadas)
    visibles <- resaltadas
  } else if (is.null(resaltadas)) {
    colores <- stats::setNames(rep(.color[["azul"]], length(regiones)), regiones)
    visibles <- character(0)
  } else {
    colores <- stats::setNames(.colores_discretos(length(regiones), paleta),
                               regiones)
    visibles <- regiones
  }
  df$frente <- df$region %in% visibles
  # Las líneas resaltadas se dibujan sobre las demás.
  capas <- list(df[!df$frente, ], df[df$frente, ])

  # ---- Líneas ----
  grupo <- if (por_indicador) {
    ggplot2::aes(.data$edicion, .data$valor, colour = .data$region,
                 linetype = .data$indicador_txt,
                 group = interaction(.data$region, .data$indicador_txt))
  } else {
    ggplot2::aes(.data$edicion, .data$valor, colour = .data$region,
                 group = .data$region)
  }

  p <- ggplot2::ggplot(df, grupo)
  if (nrow(capas[[1]])) {
    p <- p + ggplot2::geom_line(data = capas[[1]], linewidth = 0.45,
                                alpha = if (length(visibles)) 1 else 0.55)
  }
  if (nrow(capas[[2]])) {
    p <- p + ggplot2::geom_line(data = capas[[2]], linewidth = 1.1,
                                lineend = "round", linejoin = "round")
    if (isTRUE(puntos)) {
      # Todas las ediciones llevan un punto y la última, uno mayor.
      final <- capas[[2]]$edicion == max(capas[[2]]$edicion)
      p <- p +
        ggplot2::geom_point(data = capas[[2]][!final, ], size = 1.6) +
        ggplot2::geom_point(data = capas[[2]][final, ], shape = 21,
                            ggplot2::aes(fill = .data$region), size = 2.8,
                            colour = "white", stroke = 0.7,
                            show.legend = FALSE) +
        ggplot2::scale_fill_manual(values = colores, guide = "none")
    }
  }

  # ---- Nombre y dato al final de cada línea ----
  rotular <- paneles == 1 && !por_indicador && length(visibles) > 0 &&
    length(visibles) <= 12
  espacio <- 0.05
  if (rotular) {
    fin <- df |>
      dplyr::filter(.data$frente) |>
      dplyr::slice_max(.data$edicion, n = 1, by = "region") |>
      dplyr::mutate(rotulo = paste(
        .data$region, .formato_valor(.data$valor, .data$unidad), sep = "  "
      ))
    espacio <- min(max(0.017 * max(nchar(fin$rotulo)), 0.2), 0.36)
    p <- p + .g_repel_dentro(
      data = fin, ggplot2::aes(label = .data$rotulo),
      hjust = 0, nudge_x = diff(range(ediciones)) * 0.025, direction = "y",
      size = 3.5, fontface = "bold", segment.colour = NA, seed = 1,
      xlim = c(max(ediciones), NA)
    )
  }

  # ---- Paneles ----
  if (paneles > 1) {
    p <- p + ggplot2::facet_wrap(
      ~panel, ncol = min(3, paneles),
      scales = if (libre) "free_y" else "fixed",
      labeller = ggplot2::label_wrap_gen(25)
    )
    # Con escala propia, los extremos quedan junto al borde y se cortaban.
    if (libre) p <- p + ggplot2::coord_cartesian(clip = "off")
  }

  # ---- Ejes: solo las ediciones que caben en el ancho de cada panel ----
  marcas <- ediciones
  if (paneles > 1 && length(marcas) > 4) {
    salto <- if (length(marcas) > 6) 3 else 2
    marcas <- marcas[(length(marcas) - seq_along(marcas)) %% salto == 0]
  }
  limites <- if (libre) NULL else .limites_puntaje(df$valor)

  # ---- Gráfico ----
  p +
    ggplot2::scale_colour_manual(
      values = colores, breaks = visibles, name = NULL,
      guide = if (rotular || !length(visibles)) "none" else "legend"
    ) +
    ggplot2::scale_x_continuous(
      breaks = marcas,
      expand = ggplot2::expansion(mult = c(0.02, espacio))
    ) +
    ggplot2::scale_y_continuous(
      limits = limites,
      breaks = if (libre) ggplot2::waiver() else .marcas_puntaje(limites),
      n.breaks = if (libre && paneles > 3) 4 else 5,
      labels = .marca_eje
    ) +
    ggplot2::labs(title = .cortar(titulo, 60), subtitle = .cortar(subtitulo),
                  x = NULL, y = eje, linetype = NULL, caption = nota) +
    tema_incore() +
    ggplot2::theme(panel.grid.major.x = ggplot2::element_blank())
}
