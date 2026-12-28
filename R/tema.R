.letra <- function() getOption("incorer.letra", "")

.letra_titulo <- function() getOption("incorer.letra_titulo", .letra())

# Rótulos dentro del gráfico, con la misma letra que el tema.
.g_texto <- function(..., family = .letra()) {
  ggplot2::geom_text(..., family = family)
}

.g_repel <- function(..., family = .letra()) {
  ggrepel::geom_text_repel(..., family = family)
}

#' Letras de los gráficos
#'
#' Los gráficos usan la letra del sistema, que está disponible en cualquier
#' equipo. `letras_incore()` activa hasta cerrar la sesión la letra de IncoreR
#' Web, Archivo en dos anchos, que viene con el paquete y no hay que instalar.
#'
#' Las letras se ven en los dispositivos gráficos del paquete ragg.
#' [ggplot2::ggsave()] lo usa para los archivos PNG si está instalado. En RStudio
#' se elige en las opciones globales, en "General", "Graphics", con el valor AGG.
#' En un documento de Quarto o R Markdown se indica con `dev = "ragg_png"`. El
#' dispositivo [grDevices::pdf()] no las admite.
#'
#' @param activar Con `FALSE` se vuelve a la letra del sistema.
#' @return `TRUE` si las letras quedan activas, de forma invisible.
#' @family aspecto
#' @examples
#' \dontrun{
#' letras_incore()
#' grafico <- general_barras(2025)
#' ggplot2::ggsave("puntajes.png", grafico, width = 8, height = 6)
#' letras_incore(FALSE)
#' }
#' @export
letras_incore <- function(activar = TRUE) {
  if (!isTRUE(activar)) {
    options(incorer.letra = NULL, incorer.letra_titulo = NULL)
    return(invisible(FALSE))
  }
  .requiere("systemfonts", "usar las letras del paquete")
  .requiere("ragg", "dibujar con las letras del paquete")
  letras <- c(texto = "Archivo incorer", titulo = "Archivo condensada incorer")
  # Una letra solo se puede registrar una vez por sesión.
  faltan <- !letras %in% systemfonts::registry_fonts()$family
  archivo <- function(x) system.file("letras", x, package = "incorer")
  if (faltan[1]) {
    systemfonts::register_font(letras[["texto"]],
                               plain = archivo("Archivo-Regular.ttf"),
                               bold = archivo("Archivo-SemiBold.ttf"))
  }
  if (faltan[2]) {
    systemfonts::register_font(letras[["titulo"]],
                               plain = archivo("Archivo-CondensedBold.ttf"),
                               bold = archivo("Archivo-CondensedBold.ttf"))
  }
  options(incorer.letra = letras[["texto"]],
          incorer.letra_titulo = letras[["titulo"]])
  invisible(TRUE)
}

#' Tema de los gráficos del paquete
#'
#' Tema de ggplot2 que usan todos los gráficos de incorer. Se puede agregar a
#' otros gráficos o usar como base para ajustar los del paquete.
#'
#' @param base_size Tamaño de letra, en puntos.
#' @param base_family Tipo de letra. Se puede fijar para toda la sesión con
#'   `options(incorer.letra = "Archivo")` o activar las del paquete con
#'   [letras_incore()].
#' @param titulo_family Tipo de letra del título.
#' @return Un tema de ggplot2.
#' @family aspecto
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) + geom_point() + tema_incore()
#' @export
tema_incore <- function(base_size = 12,
                        base_family = getOption("incorer.letra", ""),
                        titulo_family = getOption("incorer.letra_titulo",
                                                  base_family)) {
  tinta <- .color[["tinta"]]
  tinta2 <- .color[["tinta2"]]
  tema <- ggplot2::theme_minimal(base_size = base_size,
                                 base_family = base_family) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = tinta),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      axis.text = ggplot2::element_text(colour = tinta,
                                        size = ggplot2::rel(0.85)),
      axis.title = ggplot2::element_text(colour = tinta2,
                                         size = ggplot2::rel(0.85)),
      axis.title.x = ggplot2::element_text(
        margin = ggplot2::margin(t = 6)
      ),
      plot.title = ggplot2::element_text(family = titulo_family, face = "bold",
                                         size = ggplot2::rel(1.5),
                                         margin = ggplot2::margin(b = 5)),
      plot.subtitle = ggplot2::element_text(
        colour = tinta2, lineheight = 1.15, margin = ggplot2::margin(b = 12)
      ),
      plot.title.position = "plot",
      plot.caption = ggplot2::element_text(
        colour = .color[["tinta2"]], size = ggplot2::rel(0.8), hjust = 0,
        lineheight = 1.2, margin = ggplot2::margin(t = 12)
      ),
      plot.caption.position = "plot",
      plot.margin = ggplot2::margin(16, 18, 12, 16),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = .color[["suave"]],
                                               linewidth = 0.35),
      panel.spacing.x = ggplot2::unit(24, "pt"),
      panel.spacing.y = ggplot2::unit(16, "pt"),
      strip.clip = "off",
      strip.text = ggplot2::element_text(face = "bold", hjust = 0, vjust = 0,
                                         size = ggplot2::rel(0.88),
                                         margin = ggplot2::margin(4, 0, 6, 0)),
      legend.position = "top",
      legend.justification = "left",
      # La leyenda empieza donde empieza el título.
      legend.location = "plot",
      legend.margin = ggplot2::margin(0, 0, 4, 0),
      legend.title = ggplot2::element_text(colour = tinta2,
                                           size = ggplot2::rel(0.8)),
      legend.text = ggplot2::element_text(size = ggplot2::rel(0.88)),
      legend.key.size = ggplot2::unit(12, "pt"),
      legend.key.spacing.x = ggplot2::unit(12, "pt")
    )
  class(tema) <- c("incore_tema", class(tema))
  tema
}
