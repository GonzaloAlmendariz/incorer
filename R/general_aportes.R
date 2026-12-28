#' @rdname cambio_region
#' @export
general_aportes <- function(desde,
                            hasta = NULL,
                            region,
                            pilar = NULL,
                            usar_codigos = TRUE) {

  # ---- Validaciones ----
  ediciones <- .dos_ediciones(desde, hasta)
  if (missing(region)) region <- NULL
  region <- .una_region(region, usar_codigos)

  # ---- Datos: los seis pilares o los indicadores de uno ----
  df <- cambio_region(ediciones[1], ediciones[2], region, usar_codigos)
  if (.pilar_o_general(pilar, usar_codigos) == "GEN") pilar <- NULL
  if (is.null(pilar)) {
    total <- df[1, ]
    df <- df[df$nivel == "Pilar", ]
    titulo <- paste0("Cambio del puntaje general, ", region)
  } else {
    pilar <- .un_pilar(pilar, usar_codigos)
    total <- df[df$nivel == "Pilar" & df$codigo == pilar, ]
    df <- df[df$nivel == "Indicador" & startsWith(df$codigo, pilar), ]
    titulo <- paste0("Cambio del puntaje general, ", region, ", ",
                     .nombre_pilar(pilar))
  }

  # ---- Rótulos y orden de las barras ----
  # El aporte de un indicador suele ser de milésimas.
  df$texto <- .con_signo(df$aporte, if (is.null(pilar)) 2 else 3)
  df$sentido <- factor(ifelse(df$aporte >= 0, "Aumento", "Reducción"),
                       c("Aumento", "Reducción"))
  df$nombre <- ifelse(is.na(df$situacion), df$nombre,
                      paste0(df$nombre, " (", .minuscula(df$situacion), ")"))
  df$nombre <- stringr::str_wrap(df$nombre, 38)
  df$nombre <- factor(df$nombre, df$nombre[order(df$aporte)])

  # ---- Subtítulo con el cambio total ----
  signo <- .con_signo(total$aporte)
  subtitulo <- if (is.null(pilar)) {
    sprintf("De %.2f en %d a %.2f en %d: %s puntos", total$puntaje_desde,
            ediciones[1], total$puntaje_hasta, ediciones[2], signo)
  } else {
    sprintf("Este pilar aporta %s puntos al cambio de %d a %d", signo,
            ediciones[1], ediciones[2])
  }
  lados <- c(any(df$aporte < 0), any(df$aporte > 0))

  # ---- Gráfico ----
  ggplot2::ggplot(df, ggplot2::aes(.data$aporte, .data$nombre)) +
    ggplot2::geom_col(ggplot2::aes(fill = .data$sentido), width = 0.62) +
    ggplot2::geom_vline(xintercept = 0, linewidth = 0.4,
                        colour = .color[["tinta2"]]) +
    .g_texto_dentro(
      ggplot2::aes(label = .data$texto,
                   hjust = ifelse(.data$aporte >= 0, -0.25, 1.25)),
      size = 3.3, colour = .color[["tinta"]]
    ) +
    ggplot2::scale_fill_manual(
      values = c(Aumento = .color[["petroleo"]], `Reducción` = .color[["magenta"]]),
      name = NULL, guide = "none"
    ) +
    ggplot2::scale_x_continuous(
      labels = function(x) .con_signo(x, .decimales_eje(x)),
      expand = ggplot2::expansion(mult = ifelse(lados, 0.14, 0.02))
    ) +
    ggplot2::labs(
      title = .cortar(titulo, 60), subtitle = .cortar(subtitulo),
      x = "Puntos del puntaje general", y = NULL,
      caption = paste(citar_incore(ediciones[2], "nota"),
                      "El reparto es un cálculo propio.")
    ) +
    tema_incore() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}
