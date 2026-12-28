#' @rdname diferencia_regiones
#' @export
general_diferencia <- function(edicion = NULL,
                               region,
                               otra,
                               pilar = NULL,
                               usar_codigos = TRUE) {

  # ---- Validaciones ----
  edicion <- .una_edicion(edicion)
  nombres <- c(.una_region(region, usar_codigos), .una_region(otra, usar_codigos))

  # ---- Datos: los seis pilares o los indicadores de uno ----
  df <- diferencia_regiones(edicion, region, otra, usar_codigos)
  if (.pilar_o_general(pilar, usar_codigos) == "GEN") pilar <- NULL
  if (is.null(pilar)) {
    total <- df$aporte[1]
    df <- df[df$nivel == "Pilar", ]
    titulo <- "Diferencia del puntaje general"
  } else {
    pilar <- .un_pilar(pilar, usar_codigos)
    total <- df$aporte[df$codigo == pilar]
    df <- df[df$nivel == "Indicador" & startsWith(df$codigo, pilar), ]
    titulo <- paste0("Diferencia del puntaje general, ", .nombre_pilar(pilar))
  }

  # ---- Color y orden de las barras ----
  df$favor <- factor(ifelse(df$aporte >= 0, nombres[1], nombres[2]), nombres)
  # La leyenda y el eje central solo hacen falta si los aportes favorecen a las dos.
  ambas <- length(unique(df$favor)) == 2
  if (!ambas) df$aporte <- abs(df$aporte)
  df$nombre <- stringr::str_wrap(df$nombre, 34)
  df$nombre <- factor(df$nombre, df$nombre[order(df$aporte)])

  # ---- Resumen para el subtítulo ----
  mayor  <- if (total >= 0) nombres else rev(nombres)
  puntos <- sprintf("%.2f", abs(total))
  resumen <- if (abs(total) < 0.005) {
    paste(nombres[1], "y", nombres[2], "tienen el mismo puntaje",
          if (!is.null(pilar)) "en este pilar")
  } else if (is.null(pilar)) {
    paste(mayor[1], "tiene", puntos, "puntos más que", mayor[2])
  } else {
    paste("Este pilar aporta", puntos, "puntos a favor de", mayor[1],
          "frente a", mayor[2])
  }

  # ---- Gráfico ----
  ggplot2::ggplot(df, ggplot2::aes(.data$aporte, .data$nombre)) +
    ggplot2::geom_col(ggplot2::aes(fill = .data$favor), width = 0.62) +
    ggplot2::geom_vline(xintercept = 0, linewidth = 0.4,
                        colour = .color[["tinta2"]]) +
    .g_texto_dentro(
      ggplot2::aes(label = sprintf("%.2f", abs(.data$aporte)),
                   hjust = ifelse(.data$aporte >= 0, -0.25, 1.25)),
      size = 3.3, colour = .color[["tinta"]]
    ) +
    ggplot2::scale_fill_manual(
      values = stats::setNames(.color[c("magenta", "azul")], nombres),
      labels = function(x) paste("A favor de", x), name = NULL,
      guide = if (ambas) "legend" else "none"
    ) +
    ggplot2::scale_x_continuous(
      labels = function(x) sprintf("%.*f", .decimales_eje(x), abs(x)),
      expand = ggplot2::expansion(mult = c(if (ambas) 0.12 else 0, 0.12))
    ) +
    ggplot2::labs(
      title = .cortar(titulo, 60),
      subtitle = .cortar(paste0(trimws(resumen), ", INCORE ", edicion)),
      x = "Puntos del puntaje general", y = NULL,
      caption = paste(citar_incore(edicion, "nota"),
                      "El reparto es un cálculo propio.")
    ) +
    tema_incore() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}
