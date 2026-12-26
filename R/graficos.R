# Construcción de los gráficos --------------------------------------------------
# Las familias general_, indc_ y valor_ preparan los datos y comparten estas
# funciones, de modo que un mismo tipo de gráfico se ve igual en todas.

.un_valor <- function(df) {
  dplyr::filter(df, !is.na(.data$valor))
}

.sin_dato <- function(df) {
  faltan <- setdiff(unique(df$region), unique(df$region[!is.na(df$valor)]))
  if (length(faltan)) {
    message("Sin dato en la base: ", paste(faltan, collapse = ", "), ".")
  }
}

.resaltadas <- function(resaltar, regiones, usar_codigos = TRUE) {
  if (is.null(resaltar) || !length(resaltar)) return(character(0))
  elegidas <- .resolver_regiones(resaltar, usar_codigos)
  ausentes <- setdiff(elegidas, regiones)
  if (length(ausentes) == length(elegidas)) {
    stop("Ninguna región de `resaltar` está en el gráfico.", call. = FALSE)
  }
  intersect(elegidas, regiones)
}

# Color de cada región. Con la paleta "incorer" el color solo distingue las
# regiones resaltadas. Las otras paletas asignan un color a cada una.
.color_region <- function(regiones, paleta, resaltadas = character(0)) {
  regiones <- as.character(regiones)
  if (length(resaltadas)) {
    colores <- rep(.color[["tenue"]], length(regiones))
    names(colores) <- regiones
    orden <- c("magenta", "azul", "ocre", "verde", "petroleo", "lila",
               "terracota")
    propios <- if (length(resaltadas) <= 7) {
      unname(.color[orden[seq_along(resaltadas)]])
    } else {
      rep(.color[["magenta"]], length(resaltadas))
    }
    colores[resaltadas] <- propios
  } else if (paleta == "incorer") {
    colores <- rep(.color[["azul"]], length(regiones))
    names(colores) <- regiones
  } else {
    colores <- .colores_discretos(length(regiones), paleta)
    names(colores) <- regiones
  }
  if ("Perú" %in% regiones && !"Perú" %in% resaltadas) {
    colores[["Perú"]] <- .color[["tinta"]]
  }
  colores
}

# Tramo del eje del puntaje que contiene los datos, en números enteros. Se usa en
# los gráficos de puntos y líneas. Las barras empiezan siempre en 0.
.limites_puntaje <- function(x, aire = 0) {
  rango <- range(x, na.rm = TRUE) + c(-aire, aire)
  c(max(0, floor(rango[1])), min(10, ceiling(rango[2])))
}

.marcas_puntaje <- function(limites) {
  salto <- if (diff(limites) > 6) 2 else 1
  seq(ceiling(limites[1] / salto) * salto, limites[2], salto)
}

# Barras ------------------------------------------------------------------------

.g_barras <- function(df, titulo, subtitulo, nota, paleta, leyenda, resaltar,
                      usar_codigos, limites = NULL, eje = NULL) {
  .sin_dato(df)
  df <- .un_valor(df)
  df$region <- stats::reorder(df$region, df$valor)
  niveles <- levels(df$region)
  resaltadas <- .resaltadas(resaltar, niveles, usar_codigos)
  if (length(resaltadas)) resaltadas <- rev(niveles[niveles %in% resaltadas])
  colores <- if (length(resaltadas)) {
    base <- .color_region(niveles, "incorer", resaltadas)
    base[] <- .color[["claro"]]
    if ("Perú" %in% niveles) base[["Perú"]] <- .color[["tinta"]]
    base[resaltadas] <- .color[["magenta"]]
    base
  } else {
    .color_region(niveles, paleta)
  }
  con_leyenda <- isTRUE(leyenda) && paleta != "incorer" && !length(resaltadas)
  df$letra <- ifelse(df$region %in% resaltadas, "bold", "plain")

  ggplot2::ggplot(df, ggplot2::aes(.data$valor, .data$region,
                                   fill = .data$region)) +
    ggplot2::geom_col(width = 0.72, show.legend = con_leyenda) +
    .g_texto_dentro(
      ggplot2::aes(label = .data$texto,
                   fontface = .data$letra,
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

# Distancia al promedio -----------------------------------------------------------

.esquemas <- c("binario", "divergente", "semaforo", "region", "monocromo")

.g_media <- function(df, promedio, texto_promedio, titulo, subtitulo, esquema,
                     color_arriba, color_abajo, paleta_region, color_mono,
                     leyenda) {
  .sin_dato(df)
  df <- .un_valor(df)
  df$region <- stats::reorder(df$region, df$valor)
  df$dif <- df$valor - promedio
  arriba <- "Igual o mayor que el promedio"
  abajo <- "Menor que el promedio"

  escala <- NULL
  if (esquema == "binario") {
    df$color <- ifelse(df$dif < 0, abajo, arriba)
    escala <- ggplot2::scale_colour_manual(
      values = stats::setNames(c(color_arriba, color_abajo), c(arriba, abajo)),
      name = NULL
    )
  } else if (esquema == "divergente") {
    df$color <- df$dif
    tope <- max(abs(df$dif), 0.01)
    escala <- ggplot2::scale_colour_gradient2(
      low = color_abajo, mid = "grey75", high = color_arriba,
      limits = c(-tope, tope), name = "Diferencia con el promedio",
      guide = ggplot2::guide_colourbar(theme = ggplot2::theme(
        legend.key.width = ggplot2::unit(120, "pt"),
        legend.key.height = ggplot2::unit(8, "pt"),
        legend.title.position = "top"
      ))
    )
  } else if (esquema == "semaforo") {
    bandas <- c("Más de 0.25 por debajo", "Hasta 0.25 de diferencia",
                "Más de 0.25 por encima")
    df$color <- factor(
      ifelse(df$dif < -0.25, bandas[1],
             ifelse(df$dif > 0.25, bandas[3], bandas[2])),
      levels = bandas
    )
    escala <- ggplot2::scale_colour_manual(
      values = stats::setNames(c(color_abajo, "grey60", color_arriba), bandas),
      name = NULL
    )
  } else if (esquema == "region") {
    df$color <- df$region
    niveles <- levels(df$region)
    escala <- ggplot2::scale_colour_manual(
      values = stats::setNames(
        .colores_discretos(length(niveles), paleta_region), niveles
      ),
      name = "Región"
    )
  } else {
    df$color <- "unico"
    leyenda <- FALSE
    escala <- ggplot2::scale_colour_manual(values = c(unico = color_mono))
  }

  limites <- .limites_puntaje(c(df$valor, promedio), aire = 0.35)
  ggplot2::ggplot(df, ggplot2::aes(.data$valor, .data$region,
                                   colour = .data$color)) +
    ggplot2::geom_vline(xintercept = promedio, linetype = "42",
                        linewidth = 0.5, colour = .color[["tinta2"]]) +
    ggplot2::geom_segment(
      ggplot2::aes(x = promedio, xend = .data$valor, yend = .data$region),
      linewidth = 1.1
    ) +
    ggplot2::geom_point(size = 3.4) +
    .g_texto(
      ggplot2::aes(label = .data$texto,
                   hjust = ifelse(.data$dif < 0, 1.45, -0.45)),
      size = 3.2, colour = .color[["tinta"]]
    ) +
    escala +
    ggplot2::scale_x_continuous(limits = limites,
                                breaks = .marcas_puntaje(limites)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = .cortar(titulo, 60),
      subtitle = .cortar(paste0(subtitulo, ". ", texto_promedio, ": ",
                                sprintf("%.2f", promedio))),
      x = "Puntaje (0 a 10)", y = NULL, caption = .fuente_ipe()
    ) +
    tema_incore() +
    ggplot2::theme(
      legend.position = if (isTRUE(leyenda)) "top" else "none",
      panel.grid.major.y = ggplot2::element_blank()
    )
}

# Evolución -----------------------------------------------------------------------

.g_largo <- function(df, ediciones, titulo, subtitulo, nota, paleta, puntos,
                     resaltar, usar_codigos, libre = FALSE, eje = NULL,
                     por_indicador = FALSE) {
  df <- .un_valor(df)
  paneles <- if (!"panel" %in% names(df)) 1L else length(unique(df$panel))
  # Orden de mayor a menor en la última edición con datos.
  ultima <- df[df$edicion == max(df$edicion), ]
  orden <- stats::aggregate(valor ~ region, ultima, mean)
  orden <- as.character(orden$region[order(-orden$valor)])
  regiones <- union(orden, unique(df$region))
  df$region <- factor(df$region, levels = regiones)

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

  rotular <- paneles == 1 && !por_indicador && length(visibles) > 0 &&
    length(visibles) <= 12
  espacio <- 0.05
  if (rotular) {
    fin <- df[df$frente, ]
    fin <- dplyr::slice_max(fin, .data$edicion, n = 1, by = "region")
    fin$rotulo <- paste(fin$region, .formato_valor(fin$valor, fin$unidad),
                        sep = "  ")
    espacio <- min(max(0.017 * max(nchar(fin$rotulo)), 0.2), 0.36)
    p <- p + .g_repel_dentro(
      data = fin, ggplot2::aes(label = .data$rotulo),
      hjust = 0, nudge_x = diff(range(ediciones)) * 0.025, direction = "y",
      size = 3.5, fontface = "bold", segment.colour = NA, seed = 1,
      xlim = c(max(ediciones), NA)
    )
  }
  if (paneles > 1) {
    p <- p + ggplot2::facet_wrap(
      ~panel, ncol = min(3, paneles),
      scales = if (libre) "free_y" else "fixed",
      labeller = ggplot2::label_wrap_gen(25)
    )
    # Con escala propia, los extremos quedan junto al borde y se cortaban.
    if (libre) p <- p + ggplot2::coord_cartesian(clip = "off")
  }

  # Marcas que caben en el ancho de cada panel.
  marcas <- ediciones
  if (paneles > 1 && length(marcas) > 4) {
    salto <- if (length(marcas) > 6) 3 else 2
    marcas <- marcas[(length(marcas) - seq_along(marcas)) %% salto == 0]
  }
  limites <- if (libre) NULL else .limites_puntaje(df$valor)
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

# Mapa de calor -------------------------------------------------------------------

.ordenar_regiones <- function(df, ordenar) {
  df <- df[!is.na(df$valor), ]
  if (ordenar == "ninguno") {
    # Orden alfabético en español, sin separar las tildes.
    nombres <- unique(as.character(df$region))
    return(nombres[order(.simplificar(nombres))])
  }
  if (ordenar == "por_ultimo") {
    df <- df[df$columna == utils::tail(levels(droplevels(df$columna)), 1), ]
  }
  medias <- stats::aggregate(valor ~ region, df, mean)
  as.character(medias$region[order(-medias$valor)])
}

.g_calor <- function(df, titulo, subtitulo, paleta, ordenar, anotar, leyenda) {
  orden <- .ordenar_regiones(df, ordenar)
  orden <- union(orden, unique(df$region))
  df$region <- factor(df$region, levels = rev(orden))
  limites <- c(0, 10)
  p <- ggplot2::ggplot(df, ggplot2::aes(.data$columna, .data$region,
                                        fill = .data$valor)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.9) +
    .escala_continua(paleta, limites, "Puntaje (0 a 10)")
  if (isTRUE(anotar)) {
    datos <- df[!is.na(df$valor), ]
    p <- p + .g_texto(
      data = datos,
      ggplot2::aes(label = sprintf("%.1f", .data$valor)),
      colour = .texto_sobre(datos$valor, paleta, limites), size = 3.1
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

# Radar ---------------------------------------------------------------------------

.auto3 <- function(df) {
  medias <- stats::aggregate(valor ~ region, df, mean)
  medias <- medias[order(medias$valor), ]
  n <- nrow(medias)
  if (n < 3) {
    stop("Se necesitan al menos tres regiones para la selección automática.",
         call. = FALSE)
  }
  elegidas <- medias$region[c(n, ceiling(n / 2), 1)]
  message("Regiones elegidas por su promedio (mayor, central y menor): ",
          paste(elegidas, collapse = ", "), ".")
  elegidas
}

.g_radar <- function(df, ejes, titulo, subtitulo, paleta, alpha, puntos,
                     max_regiones) {
  df <- .un_valor(df)
  ejes <- ejes[names(ejes) %in% df$eje]
  k <- length(ejes)
  if (k < 3) {
    stop("El radar necesita al menos tres ejes con datos. Para uno o dos ",
         "indicadores conviene un gráfico de barras.", call. = FALSE)
  }
  # De mayor a menor promedio, el mismo orden que usan las series.
  medias <- stats::aggregate(valor ~ region, df, mean)
  regiones <- as.character(medias$region[order(-medias$valor)])
  if (length(regiones) > max_regiones) {
    warning("El radar tiene ", length(regiones), " regiones. Con más de ",
            max_regiones, " las líneas se superponen.", call. = FALSE)
  }
  incompletas <- names(which(table(df$region) < k))
  if (length(incompletas)) {
    message("Faltan datos en algún eje para: ",
            paste(incompletas, collapse = ", "), ".")
  }

  # El primer eje va arriba y los demás siguen el sentido del reloj.
  angulo <- stats::setNames(pi / 2 - 2 * pi * (seq_len(k) - 1) / k, names(ejes))
  punto <- function(eje, radio) {
    data.frame(x = radio * cos(angulo[eje]), y = radio * sin(angulo[eje]))
  }
  df <- cbind(df[c("region", "eje", "valor")], punto(df$eje, df$valor))
  df$region <- factor(df$region, levels = regiones)
  df <- df[order(df$region, match(df$eje, names(ejes))), ]

  malla <- do.call(rbind, lapply(seq(2, 10, 2), function(r) {
    cbind(nivel = r, punto(names(ejes), r))
  }))
  rayos <- punto(names(ejes), 10)
  rotulos <- cbind(punto(names(ejes), 10.8), texto = unname(ejes))
  colores <- stats::setNames(.colores_discretos(length(regiones), paleta),
                             regiones)

  p <- ggplot2::ggplot() +
    ggplot2::geom_polygon(
      data = malla, ggplot2::aes(.data$x, .data$y, group = .data$nivel),
      fill = NA, colour = "#DDD6D9", linewidth = 0.35
    ) +
    ggplot2::geom_segment(
      data = rayos, ggplot2::aes(x = 0, y = 0, xend = .data$x, yend = .data$y),
      colour = "#DDD6D9", linewidth = 0.4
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

# Un panel por indicador, con su escala. El nombre va en el rótulo del panel y la
# unidad debajo, con letra corriente. El rótulo reserva las líneas de la unidad, de
# modo que el texto queda fuera del área de los datos.
.paneles_libres <- function(df, columnas = 2L) {
  unidades <- unique(df[c("panel", "unidad_txt")])
  unidades <- unidades[order(unidades$panel), ]
  lineas <- stringr::str_count(unidades$unidad_txt, "\n") + 1
  # Los paneles de una misma fila reservan el mismo espacio.
  fila <- ceiling(seq_along(lineas) / columnas)
  reserva <- stats::ave(lineas, fila, FUN = max)
  unidades$reserva <- reserva
  unidades$texto <- paste0(unidades$unidad_txt, strrep("\n", reserva - lineas))
  rotulo <- stats::setNames(
    paste0(unidades$panel, strrep("\n", reserva)), unidades$panel
  )
  list(
    .g_texto_panel(data = unidades, inherit.aes = FALSE,
                   ggplot2::aes(-Inf, Inf, label = .data$texto,
                                vjust = -0.45 / .data$reserva), hjust = 0,
                   size = 3.1, lineheight = 1.05,
                   colour = .color[["tinta2"]]),
    ggplot2::facet_wrap(~panel, scales = "free", ncol = columnas,
                        labeller = ggplot2::as_labeller(rotulo)),
    ggplot2::coord_cartesian(clip = "off"),
    ggplot2::scale_x_continuous(labels = .marca_eje),
    ggplot2::scale_y_discrete(labels = NULL,
                              expand = ggplot2::expansion(add = 0.45)),
    tema_incore(),
    ggplot2::theme(panel.spacing.y = ggplot2::unit(6, "pt"),
                   strip.text = ggplot2::element_text(
                     margin = ggplot2::margin(4, 0, 5, 0)
                   ))
  )
}

# Dispersión por categorías ---------------------------------------------------------

.g_puntos <- function(df, titulo, subtitulo, nota, paleta, resaltar,
                      usar_codigos, promedio = NULL, ancho = 0.08, alto = 0,
                      leyenda = TRUE, libre = FALSE) {
  df <- .un_valor(df)
  regiones <- sort(unique(as.character(df$region)))
  resaltadas <- .resaltadas(resaltar, regiones, usar_codigos)
  colores <- .color_region(regiones, paleta, resaltadas)
  visibles <- if (length(resaltadas)) resaltadas else if (paleta != "incorer") regiones
  df$frente <- df$region %in% resaltadas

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
  if (!is.null(promedio)) {
    medias <- dplyr::summarise(df, valor = mean(.data$valor),
                               .by = c("categoria"))
    p <- p + ggplot2::geom_point(
      data = medias, shape = promedio$shape, size = promedio$size,
      colour = promedio$color, fill = promedio$fill, stroke = 0.7
    )
  }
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
                  x = if (libre) NULL else "Puntaje (0 a 10)", y = NULL,
                  caption = nota)
}

# Distribución ------------------------------------------------------------------------

.g_distribucion <- function(df, titulo, subtitulo, nota, tipo, jitter, paleta,
                            linea, leyenda, libre = FALSE) {
  df <- .un_valor(df)
  n <- length(unique(df$region))
  if (n < 5) {
    warning("La selección tiene ", n, " regiones. Con tan pocos casos la ",
            "distribución no es informativa.", call. = FALSE)
  }
  medianas <- stats::aggregate(valor ~ categoria, df, stats::median)
  niveles <- as.character(medianas$categoria[order(medianas$valor)])
  if (!libre) df$categoria <- factor(df$categoria, levels = niveles)

  colores <- if (paleta == "incorer") {
    rep("#DDE2FC", length(niveles))
  } else {
    grDevices::colorRampPalette(.colores_continuos(paleta))(length(niveles))
  }
  names(colores) <- niveles

  geom <- if (tipo == "boxplot") {
    ggplot2::geom_boxplot(width = 0.55, linewidth = 0.5,
                          colour = .color[["oscuro"]],
                          outlier.shape = if (isTRUE(jitter)) NA else 19,
                          outlier.size = 1.6)
  } else {
    ggplot2::geom_violin(width = 0.9, linewidth = 0.5,
                         colour = .color[["oscuro"]])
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
  if (isTRUE(linea)) {
    medias <- if (libre) {
      stats::aggregate(valor ~ panel, df, mean)
    } else {
      data.frame(valor = mean(df$valor))
    }
    p <- p + ggplot2::geom_segment(
      data = medias, inherit.aes = FALSE,
      ggplot2::aes(x = .data$valor, xend = .data$valor), y = -Inf,
      yend = Inf, linetype = "42", linewidth = 0.6,
      colour = .color[["magenta"]]
    )
    subtitulo <- paste0(subtitulo, ". Línea punteada: promedio de las regiones")
  }
  p <- if (libre) {
    p + .paneles_libres(df)
  } else {
    p + ggplot2::scale_x_continuous(limits = c(0, 10), breaks = seq(0, 10, 2)) +
      tema_incore()
  }
  p +
    ggplot2::scale_fill_manual(values = colores, name = NULL) +
    ggplot2::labs(title = .cortar(titulo, 60), subtitle = .cortar(subtitulo),
                  x = if (libre) NULL else "Puntaje (0 a 10)", y = NULL,
                  caption = nota) +
    ggplot2::theme(
      legend.position = if (isTRUE(leyenda) && paleta != "incorer") "top" else "none",
      panel.grid.major.y = ggplot2::element_blank()
    )
}
