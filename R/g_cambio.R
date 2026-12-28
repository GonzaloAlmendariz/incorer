# Cambio entre dos ediciones. Lo comparten general_, indc_ y valor_cambio().
.g_cambio <- function(df, ediciones, titulo, subtitulo, nota, eje, unidad,
                      sentido = 1, limites = NULL, resaltar = NULL,
                      usar_codigos = TRUE) {

  # ---- Una fila por región, con el dato de cada edición ----
  tabla <- tidyr::pivot_wider(df[c("region", "edicion", "valor")],
                              names_from = "edicion", values_from = "valor")
  names(tabla) <- c("region", "inicio", "fin")[
    match(names(tabla), c("region", ediciones))
  ]
  sin_dato <- is.na(tabla$inicio) | is.na(tabla$fin)
  if (all(sin_dato)) {
    stop("Ninguna región tiene dato en las dos ediciones.", call. = FALSE)
  }
  if (any(sin_dato)) {
    message("Sin dato en alguna de las dos ediciones: ",
            paste(tabla$region[sin_dato], collapse = ", "), ".")
  }
  tabla <- tabla[!sin_dato, ]

  # ---- Cambio, rótulo y sentido ----
  tabla$cambio <- tabla$fin - tabla$inicio
  tabla$region <- stats::reorder(tabla$region, tabla$cambio * sentido)
  decimales <- if (.tipo_unidad(unidad) %in% c("porcentaje", "puntos",
                                              "centavos", "horas")) 1 else 2
  tabla$texto <- .con_signo(tabla$cambio, decimales)
  # Un cambio que se escribe como cero no se pinta como mejora ni retroceso.
  tabla$efecto <- factor(
    dplyr::case_when(!grepl("^[+\u2212]", tabla$texto) ~ "Sin cambio",
                     tabla$cambio * sentido > 0 ~ "Mejora",
                     TRUE ~ "Retroceso"),
    c("Mejora", "Sin cambio", "Retroceso")
  )

  # ---- Eje, colores y regiones resaltadas ----
  if (!is.null(limites)) {
    limites <- .limites_puntaje(c(tabla$inicio, tabla$fin), aire = 0.2)
  }
  tabla$borde <- pmax(tabla$inicio, tabla$fin)
  resaltadas <- .resaltadas(resaltar, levels(tabla$region), usar_codigos)
  tabla$frente <- !length(resaltadas) | tabla$region %in% resaltadas
  colores <- c(Mejora = .color[["petroleo"]], `Sin cambio` = .color[["tinta2"]],
               Retroceso = .color[["magenta"]])

  # ---- Gráfico ----
  ggplot2::ggplot(tabla, ggplot2::aes(y = .data$region,
                                      colour = .data$efecto)) +
    ggplot2::geom_segment(
      ggplot2::aes(x = .data$inicio, xend = .data$fin, yend = .data$region),
      linewidth = 1.1, alpha = .opacidad(tabla$frente)
    ) +
    .en_su_fila(ggplot2::geom_point(ggplot2::aes(.data$inicio), size = 2.6, shape = 21,
                                    fill = "white", stroke = 1,
                                    alpha = .opacidad(tabla$frente)),
                filas = nrow(tabla)) +
    .en_su_fila(ggplot2::geom_point(ggplot2::aes(.data$fin), size = 3.4,
                                    alpha = .opacidad(tabla$frente)),
                filas = nrow(tabla)) +
    .g_texto_dentro(
      ggplot2::aes(.data$borde, label = .data$texto,
                   fontface = .letra_resaltada(.data$region, resaltadas),
                   # La misma separación del punto con cualquier largo de texto.
                   hjust = -2 / nchar(.data$texto)),
      size = 3.2, colour = .color[["tinta"]], show.legend = FALSE
    ) +
    ggplot2::scale_colour_manual(values = colores, name = NULL,
                                 drop = TRUE) +
    ggplot2::scale_x_continuous(
      limits = limites,
      breaks = if (is.null(limites)) ggplot2::waiver() else
        .marcas_puntaje(limites),
      labels = .marca_eje,
      expand = ggplot2::expansion(mult = c(0.03, 0.1))
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = .cortar(titulo, 60),
      subtitle = .cortar(paste0(
        subtitulo, ". Círculo\u00a0vacío:\u00a0", ediciones[1],
        ". Círculo\u00a0lleno:\u00a0", ediciones[2]
      )),
      x = eje, y = NULL, caption = nota
    ) +
    tema_incore() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}
