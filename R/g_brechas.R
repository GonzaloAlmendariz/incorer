.g_brechas <- function(ediciones, pilar = NULL, n = 5, usar_codigos = TRUE,
                       region = NULL, columnas = 3) {

  # ---- Datos ----
  if (.pilar_o_general(pilar, usar_codigos) == "GEN") pilar <- NULL
  df <- brecha_regiones(ediciones, pilar, n, usar_codigos, region)
  if (!is.null(region)) region <- .una_region(region, usar_codigos)
  ediciones <- sort(unique(df$edicion))
  if (is.null(pilar)) {
    usados <- df$indicadores[df$codigo == "GEN"][1]
    titulo <- "Brecha entre regiones"
    df <- df[df$codigo != "GEN" | length(unique(df$codigo)) == 1, ]
  } else {
    usados <- length(unique(df$codigo))
    titulo <- paste0(.nombre_pilar(.un_pilar(pilar, usar_codigos)),
                     ", brecha entre regiones")
  }
  df <- df[!is.na(df$brecha), ]

  # ---- Lugar de los números de la primera y la última edición ----
  extremo <- df[df$edicion %in% range(ediciones), ]
  extremo$lado <- ifelse(extremo$edicion == min(ediciones), 0, 1)
  # Cada número se escribe por fuera de la franja, también si la línea sube o baja
  # hacia la edición vecina.
  vecina <- c(ediciones[2], ediciones[length(ediciones) - 1])
  otro <- match(
    paste(extremo$codigo, ifelse(extremo$lado == 0, vecina[1], vecina[2])),
    paste(df$codigo, df$edicion)
  )
  extremo$y_superior <- pmax(extremo$superior, df$superior[otro], na.rm = TRUE)
  extremo$y_inferior <- pmin(extremo$inferior, df$inferior[otro], na.rm = TRUE)
  if (!is.null(region)) {
    # La línea de la región no cruza un número que esté a su lado.
    for (propio in list(extremo$puntaje, df$puntaje[otro])) {
      sobre <- which(propio > extremo$y_superior & propio < extremo$y_superior + 1.6)
      extremo$y_superior[sobre] <- propio[sobre]
      bajo <- which(propio < extremo$y_inferior & propio > extremo$y_inferior - 1.6)
      extremo$y_inferior[bajo] <- propio[bajo]
    }
  }

  # ---- Rótulos de los paneles ----
  cambio <- vapply(split(extremo, extremo$codigo), function(x) {
    x <- x[order(x$edicion), ]
    paste0("Brecha: ", paste(sprintf("%.2f", x$brecha), "en", x$edicion,
                             collapse = ", "))
  }, character(1))
  df$panel <- factor(df$codigo, unique(df$codigo))
  extremo$panel <- factor(extremo$codigo, levels(df$panel))
  textos <- data.frame(panel = factor(levels(df$panel), levels(df$panel)),
                       texto = unname(cambio[levels(df$panel)]))
  nombres <- stats::setNames(
    stringr::str_wrap(df$nombre[match(levels(df$panel), df$codigo)], 34),
    levels(df$panel)
  )

  # ---- Eje y leyenda ----
  marcas <- if (length(ediciones) > 5) {
    unique(c(min(ediciones), ediciones[ceiling(length(ediciones) / 2)],
             max(ediciones)))
  } else {
    ediciones
  }
  leyenda <- if (n == 1) {
    c("Región con mayor puntaje", "Región con menor puntaje")
  } else {
    paste("Las", n, "con", c("mayor", "menor"), "puntaje")
  }
  linea_region <- if (!is.null(region)) {
    ggplot2::geom_line(ggplot2::aes(y = .data$puntaje, colour = "region"),
                       linewidth = 0.8, linetype = "42", na.rm = TRUE)
  }
  numero <- function(columna, ajuste) {
    .g_texto_escala(
      data = extremo,
      ggplot2::aes(.data$edicion, .data[[paste0("y_", columna)]],
                   label = sprintf("%.1f", .data[[columna]]),
                   hjust = .data$lado), vjust = ajuste,
      size = 3, colour = .color[["tinta"]], pulgadas = 0.9
    )
  }

  # ---- Gráfico ----
  ggplot2::ggplot(df, ggplot2::aes(.data$edicion)) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = .data$inferior, ymax = .data$superior),
      fill = .color[["dato_suave"]], alpha = 0.6
    ) +
    ggplot2::geom_line(ggplot2::aes(y = .data$superior,
                                    colour = "superior"), linewidth = 1) +
    ggplot2::geom_line(ggplot2::aes(y = .data$inferior,
                                    colour = "inferior"), linewidth = 1) +
    linea_region +
    numero("superior", -0.7) + numero("inferior", 1.6) +
    .g_texto_panel(data = textos,
                   ggplot2::aes(-Inf, Inf, label = .data$texto), hjust = 0,
                   vjust = -0.5, size = 3.1, colour = .color[["tinta2"]]) +
    ggplot2::facet_wrap(~panel, ncol = columnas,
                        labeller = ggplot2::as_labeller(nombres)) +
    ggplot2::scale_colour_manual(
      values = c(superior = .color[["dato_fuerte"]], region = .color[["tinta"]],
                 inferior = .color[["baja"]]),
      breaks = c("superior", if (!is.null(region)) "region", "inferior"),
      labels = append(leyenda, region, 1), name = NULL
    ) +
    ggplot2::scale_x_continuous(breaks = marcas,
                                expand = ggplot2::expansion(mult = 0.06)) +
    ggplot2::scale_y_continuous(limits = c(0, 10), breaks = seq(0, 10, 2),
                                expand = ggplot2::expansion(mult = c(0.1, 0.12))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = titulo,
      subtitle = .cortar(paste0(if (n == 1) "Puntaje de 0 a 10, " else
                                  "Puntaje promedio, de 0 a 10, ",
                                if (length(ediciones) == 2) {
                                  paste("ediciones", ediciones[1], "y", ediciones[2])
                                } else {
                                  .con_edicion(ediciones)
                                })),
      x = NULL, y = NULL,
      caption = .cortar(paste0(
        .fuente_ipe(), " Cálculo propio con los ", usados,
        " indicadores que tienen dato en todas las ediciones."
      ), 110)
    ) +
    tema_incore() +
    ggplot2::theme(
      legend.key.width = if (!is.null(region)) ggplot2::unit(26, "pt"),
      panel.spacing.y = ggplot2::unit(16, "pt"),
      panel.spacing.x = ggplot2::unit(18, "pt"),
      strip.text = ggplot2::element_text(margin = ggplot2::margin(4, 0, 17, 0))
    )
}
