# Ficha e informe de una región --------------------------------------------------

# Puntaje, puesto y valor de todos los indicadores de una región.
.perfil_region <- function(region, edicion) {
  df <- .puntaje_y_valor(edicion)
  df <- dplyr::mutate(
    df,
    puesto = rank(-.data$puntaje, ties.method = "min", na.last = "keep"),
    promedio = mean(.data$valor, na.rm = TRUE),
    .by = "ind_cod"
  )
  df <- df[df$region == region, ]
  df[order(match(df$ind_cod, catalogo_indicadores()$codigo)), ]
}

.puestos_generales <- function(ediciones) {
  gen <- .datos("puntaje", ediciones, NULL, "GEN")
  dplyr::mutate(gen,
                puesto = rank(-.data$valor, ties.method = "min"),
                promedio = mean(.data$valor),
                menor = min(.data$valor), mayor = max(.data$valor),
                .by = c("edicion", "pilar_cod"))
}

#' Ficha de una región
#'
#' Reúne en una sola imagen el puntaje y el puesto de la región en cada pilar, su
#' evolución frente al promedio de las 25 regiones y los indicadores en los que
#' ocupa los mejores y los últimos puestos.
#'
#' @inheritParams parametros
#' @param region Una región, por código o nombre.
#' @param n Número de indicadores en cada lista.
#' @return Un gráfico compuesto con el paquete patchwork. El tamaño recomendado
#'   para guardarlo es de 10 por 8 pulgadas.
#' @seealso [informe_region()] para el detalle de los 42 indicadores.
#' @examples
#' \dontrun{
#' ficha <- ficha_region("Cusco", 2025)
#' ggplot2::ggsave("cusco.png", ficha, width = 10, height = 8)
#' }
#' @export
ficha_region <- function(region, edicion, n = 5, usar_codigos = TRUE) {
  .requiere("patchwork", "componer la ficha")
  edicion <- .una_edicion(edicion)
  region <- .una_region(region, usar_codigos)
  disponibles <- .ediciones_base()
  disponibles <- disponibles[disponibles <= edicion]
  gen <- .puestos_generales(disponibles)
  propio <- gen[gen$region == region, ]
  actual <- propio[propio$edicion == edicion, ]
  general <- actual[actual$pilar_cod == "GEN", ]
  total <- length(unique(gen$region))

  pilares <- .g_ficha_pilares(actual[actual$pilar_cod != "GEN", ])
  serie <- propio[propio$pilar_cod == "GEN", ]
  evolucion <- if (nrow(serie) > 1) {
    .g_ficha_serie(serie, region)
  } else {
    patchwork::plot_spacer()
  }
  perfil <- .perfil_region(region, edicion)
  indicadores <- .g_ficha_indicadores(perfil, n, total)

  patchwork::wrap_plots(
    patchwork::wrap_plots(pilares, evolucion, widths = c(1.15, 1)),
    indicadores, ncol = 1, heights = c(1, 1.05)
  ) +
    patchwork::plot_annotation(
      title = region,
      subtitle = sprintf(
        "INCORE %s. Puntaje general: %.2f. Puesto %d de %d regiones.",
        edicion, general$valor, general$puesto, total
      ),
      caption = .fuente_ipe,
      theme = tema_incore() + ggplot2::theme(
        plot.title = ggplot2::element_text(size = 22, face = "bold")
      )
    )
}

.tema_ficha <- function() {
  tema_incore(11) + ggplot2::theme(
    plot.title = ggplot2::element_text(size = 12, face = "bold"),
    plot.subtitle = ggplot2::element_text(size = 9),
    panel.grid.major.y = ggplot2::element_blank()
  )
}

.g_ficha_pilares <- function(df) {
  df$nombre <- factor(.nombre_pilar(df$pilar_cod), rev(.nombre_pilar(.pilares)))
  ggplot2::ggplot(df, ggplot2::aes(y = .data$nombre)) +
    ggplot2::geom_segment(
      ggplot2::aes(x = .data$menor, xend = .data$mayor, yend = .data$nombre),
      linewidth = 5, colour = .color[["suave"]]
    ) +
    ggplot2::geom_point(ggplot2::aes(.data$promedio), shape = 124, size = 4.5,
                        colour = .color[["tinta"]]) +
    ggplot2::geom_point(ggplot2::aes(.data$valor), size = 3.6,
                        colour = .color[["magenta"]]) +
    ggplot2::geom_text(
      ggplot2::aes(10.3, label = sprintf("%.2f", .data$valor)), hjust = 0,
      size = 3.2, fontface = "bold", colour = .color[["tinta"]]
    ) +
    ggplot2::geom_text(
      ggplot2::aes(12, label = paste("puesto", .data$puesto)), hjust = 0,
      size = 3, colour = .color[["tinta"]]
    ) +
    ggplot2::scale_x_continuous(limits = c(0, 14.2), breaks = seq(0, 10, 2)) +
    ggplot2::labs(
      title = "Puntaje por pilar", x = NULL, y = NULL,
      subtitle = "Franja: menor y mayor puntaje regional. Línea: promedio"
    ) +
    .tema_ficha()
}

.g_ficha_serie <- function(df, region) {
  nombres <- c(region, "Promedio regional")
  largo <- data.frame(
    edicion = rep(df$edicion, 2),
    valor = c(df$valor, df$promedio),
    serie = factor(rep(nombres, each = nrow(df)), nombres)
  )
  extremos <- df[df$edicion %in% range(df$edicion), ]
  marcas <- df$edicion[(nrow(df) - seq_len(nrow(df))) %% 3 == 0]
  ggplot2::ggplot(largo, ggplot2::aes(.data$edicion, .data$valor,
                                      colour = .data$serie)) +
    ggplot2::geom_line(linewidth = 1) +
    ggplot2::geom_point(
      data = data.frame(edicion = extremos$edicion, valor = extremos$valor,
                        serie = factor(region, nombres)),
      size = 2.4
    ) +
    ggplot2::geom_text(
      data = data.frame(edicion = extremos$edicion, valor = extremos$valor,
                        serie = factor(region, nombres)),
      ggplot2::aes(label = sprintf("%.2f", .data$valor)),
      vjust = if (mean(df$valor >= df$promedio) >= 0.5) -1.1 else 2,
      size = 3.1, show.legend = FALSE
    ) +
    ggplot2::scale_colour_manual(
      values = unname(c(.color["magenta"], .color["gris"])), guide = "none"
    ) +
    ggplot2::scale_x_continuous(breaks = marcas) +
    ggplot2::scale_y_continuous(limits = c(0, 10), breaks = seq(0, 10, 2)) +
    ggplot2::labs(title = "Evolución del puntaje general", x = NULL, y = NULL,
                  subtitle = paste0("Magenta: ", region,
                                    ". Gris: promedio de las regiones")) +
    .tema_ficha() +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_line(colour = .color[["suave"]]),
      panel.grid.major.x = ggplot2::element_blank()
    )
}

.g_ficha_indicadores <- function(perfil, n, total) {
  df <- perfil[!is.na(perfil$puesto) & !is.na(perfil$valor), ]
  df <- df[order(df$puesto, -df$puntaje), ]
  n <- min(n, floor(nrow(df) / 2))
  lados <- c("Indicadores en los primeros puestos",
             "Indicadores en los últimos puestos")
  df <- rbind(utils::head(df, n), utils::tail(df, n)[rev(seq_len(n)), ])
  df$lado <- factor(rep(lados, each = n), lados)
  df$fila <- rep(rev(seq_len(n)), 2)
  df$nombre <- .cortar(.nombre_indicador(df$ind_cod), 27)
  df$texto <- .formato_valor(df$valor, df$unidad)
  ggplot2::ggplot(df, ggplot2::aes(y = .data$fila, colour = .data$lado)) +
    ggplot2::geom_segment(ggplot2::aes(x = 1, xend = total,
                                       yend = .data$fila),
                          colour = .color[["suave"]], linewidth = 1.2) +
    ggplot2::geom_point(ggplot2::aes(.data$puesto), size = 7) +
    ggplot2::geom_text(ggplot2::aes(.data$puesto, label = .data$puesto),
                       colour = "white", size = 2.9, fontface = "bold") +
    ggplot2::geom_text(ggplot2::aes(-2, label = .data$nombre), hjust = 1,
                       size = 3.1, lineheight = 0.9,
                       colour = .color[["tinta"]]) +
    ggplot2::geom_text(ggplot2::aes(total + 3.5, label = .data$texto),
                       hjust = 0, size = 3.1, fontface = "bold",
                       colour = .color[["tinta"]]) +
    ggplot2::facet_wrap(~lado) +
    ggplot2::scale_colour_manual(
      values = unname(c(.color["petroleo"], .color["magenta"])), guide = "none"
    ) +
    ggplot2::scale_x_continuous(limits = c(-34, total + 14),
                                breaks = c(1, total)) +
    ggplot2::scale_y_continuous(limits = c(0.5, n + 0.5), breaks = NULL) +
    ggplot2::labs(
      x = NULL, y = NULL,
      subtitle = paste("Puesto entre las", total,
                       "regiones según el puntaje, y valor del indicador")
    ) +
    .tema_ficha() +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   panel.grid.major.x = ggplot2::element_blank(),
                   strip.text = ggplot2::element_text(size = 12))
}

#' Informe de una región
#'
#' Genera un documento con la ficha de la región, su puntaje y puesto en cada
#' pilar, el detalle de los 42 indicadores y las regiones con un perfil similar.
#'
#' @inheritParams ficha_region
#' @param archivo Ruta del documento. Con la extensión `.html` se crea una página
#'   web y con `.docx`, un documento de Word. Si se omite, se crea una página en
#'   la carpeta de trabajo con el nombre de la región y la edición.
#' @param abrir Si es `TRUE`, abre el documento al terminar.
#' @return La ruta del documento, de forma invisible.
#' @examples
#' \dontrun{
#' informe_region("Cusco", 2025)
#' informe_region("Cusco", 2025, "cusco.docx")
#' }
#' @export
informe_region <- function(region, edicion, archivo = NULL,
                           usar_codigos = TRUE, abrir = interactive()) {
  .requiere("rmarkdown", "generar el informe")
  .requiere("patchwork", "componer la ficha")
  edicion <- .una_edicion(edicion)
  region <- .una_region(region, usar_codigos)
  if (is.null(archivo)) {
    nombre <- gsub("[^a-z0-9]+", "-", .simplificar(region))
    archivo <- paste0("incore-", edicion, "-", sub("-$", "", nombre), ".html")
  }
  extension <- tolower(tools::file_ext(archivo))
  if (!extension %in% c("html", "docx")) {
    stop("`archivo` debe terminar en .html o .docx.", call. = FALSE)
  }
  carpeta <- normalizePath(dirname(archivo), mustWork = FALSE)
  if (!dir.exists(carpeta)) {
    stop("No existe la carpeta '", dirname(archivo), "'.", call. = FALSE)
  }

  # Se compila en una carpeta temporal porque la del paquete es de solo lectura.
  taller <- tempfile("incorer")
  dir.create(taller)
  on.exit(unlink(taller, recursive = TRUE), add = TRUE)
  file.copy(list.files(system.file("informe", package = "incorer"),
                       full.names = TRUE), taller)
  formato <- if (extension == "html") {
    rmarkdown::html_document(theme = NULL, css = "informe.css",
                             self_contained = TRUE, mathjax = NULL,
                             highlight = NULL)
  } else {
    rmarkdown::word_document()
  }
  rmarkdown::render(
    file.path(taller, "region.Rmd"), output_format = formato,
    output_file = file.path(carpeta, basename(archivo)),
    params = list(region = region, edicion = edicion),
    envir = new.env(parent = asNamespace("incorer")), quiet = TRUE
  )
  salida <- file.path(carpeta, basename(archivo))
  if (isTRUE(abrir)) utils::browseURL(salida)
  invisible(salida)
}

# Tablas del informe.
.resumen_pilares <- function(region, edicion) {
  anteriores <- .ediciones_base()
  anteriores <- anteriores[anteriores < edicion]
  previa <- if (length(anteriores)) max(anteriores) else NULL
  df <- .puestos_generales(c(previa, edicion))
  df <- df[df$region == region, ]
  codigos <- c("GEN", .pilares)
  ahora <- df[df$edicion == edicion, ]
  ahora <- ahora[match(codigos, ahora$pilar_cod), ]
  tabla <- data.frame(
    Pilar = ifelse(codigos == "GEN", "Puntaje general", .nombre_pilar(codigos)),
    Puntaje = sprintf("%.2f", ahora$valor),
    Promedio = sprintf("%.2f", ahora$promedio),
    Puesto = ahora$puesto
  )
  names(tabla)[3] <- "Promedio regional"
  if (!is.null(previa)) {
    antes <- df[df$edicion == previa, ]
    antes <- antes[match(codigos, antes$pilar_cod), ]
    tabla[[paste("Puntaje", previa)]] <- sprintf("%.2f", antes$valor)
    tabla[[paste("Puesto", previa)]] <- antes$puesto
  }
  tabla
}

.detalle_indicadores <- function(region, edicion, pilar) {
  df <- .perfil_region(region, edicion)
  df <- df[df$pilar_cod == pilar, ]
  data.frame(
    Indicador = .nombre_indicador(df$ind_cod),
    Unidad = df$unidad,
    Valor = .formato_valor(df$valor, df$unidad),
    `Promedio regional` = .formato_valor(df$promedio, df$unidad),
    Puntaje = ifelse(is.na(df$puntaje), "s. d.", sprintf("%.2f", df$puntaje)),
    Puesto = df$puesto,
    check.names = FALSE
  )
}
