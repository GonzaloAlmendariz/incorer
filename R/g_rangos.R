# Una franja por región, del mejor puesto al más bajo, con el puesto publicado.
.g_rangos <- function(df, resaltadas, titulo, subtitulo) {

  # ---- Orden y rótulos ----
  df$frente <- df$region %in% resaltadas
  df$region <- factor(df$region, rev(df$region))
  df$texto <- ifelse(df$puesto_mejor == df$puesto_menor,
                     as.character(df$puesto),
                     paste(df$puesto_mejor, "a", df$puesto_menor))
  letra <- ifelse(df$frente, "bold", "plain")
  total <- nrow(df)

  # ---- Gráfico ----
  ggplot2::ggplot(df, ggplot2::aes(y = .data$region)) +
    .en_su_fila(ggplot2::geom_segment(
      ggplot2::aes(x = .data$puesto_mejor, xend = .data$puesto_menor,
                   yend = .data$region, colour = .data$frente),
      linewidth = 3.6, lineend = "round"
    ), total) +
    .en_su_fila(ggplot2::geom_point(
      ggplot2::aes(.data$puesto, fill = .data$frente), shape = 21, size = 3.4,
      colour = "white", stroke = 0.8
    ), total) +
    .g_texto_dentro(ggplot2::aes(total + 3.4, label = .data$texto), hjust = 1,
                    size = 3.3, fontface = letra, colour = .color[["tinta"]]) +
    ggplot2::scale_colour_manual(
      values = c(`FALSE` = .color[["dato_suave"]], `TRUE` = "#EFB9AD"),
      guide = "none"
    ) +
    ggplot2::scale_fill_manual(
      values = c(`FALSE` = .color[["dato_fuerte"]], `TRUE` = .color[["elegida"]]),
      guide = "none"
    ) +
    ggplot2::scale_x_continuous(
      breaks = unique(c(1, seq(5, total, 5))),
      limits = c(0.5, total + 3.6),
      expand = ggplot2::expansion(add = c(0.2, 0))
    ) +
    ggplot2::labs(
      title = titulo,
      subtitle = .cortar(subtitulo),
      x = "Puesto", y = NULL,
      caption = paste0(.fuente_ipe(), " El rango de puestos es un cálculo propio.")
    ) +
    tema_incore() +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(hjust = 0)
    )
}
