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
#' Reúne en una sola imagen el puntaje general, el puesto y la ubicación de la
#' región, su puntaje y su puesto en cada pilar, la evolución frente al promedio
#' de las 25 regiones y los indicadores en los que ocupa los mejores y los
#' últimos puestos.
#'
#' @inheritParams parametros
#' @param region Una región, por código o nombre.
#' @param n Número de indicadores en cada lista.
#' @return Un gráfico compuesto con el paquete patchwork. El tamaño recomendado
#'   para guardarlo es de 10 por 8.6 pulgadas. En un espacio menor, como el panel
#'   de RStudio, la ficha se reduce completa si el paquete ragg está instalado.
#' @seealso [informe_region()] para el detalle de los 42 indicadores.
#' @examples
#' \dontrun{
#' ficha <- ficha_region("Cusco", 2025)
#' ggplot2::ggsave("cusco.png", ficha, width = 10, height = 8.6)
#' }
#' @export
ficha_region <- function(region, edicion = NULL, n = 5, usar_codigos = TRUE) {
  .requiere("patchwork", "componer la ficha")
  edicion <- .una_edicion(edicion)
  region <- .una_region(region, usar_codigos)
  x <- .datos_ficha(region, edicion)
  cabecera <- patchwork::wrap_plots(
    .g_ficha_cifras(x), .g_ficha_mapa(region, .color[["franja"]]),
    widths = c(4.4, 1)
  ) +
    # El mismo fondo detrás de las dos partes evita una línea entre ellas.
    patchwork::plot_annotation(theme = ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = .color[["franja"]],
                                              colour = NA),
      plot.margin = ggplot2::margin()
    ))
  # Cada fila se compone aparte para que no compartan los ejes.
  filas <- list(cabecera, .g_ficha_pilares_y_serie(x),
                .g_ficha_listas(region, edicion, n, x$total))
  ficha <- patchwork::wrap_plots(
    lapply(filas, .sin_margen),
    ncol = 1, heights = c(0.62, 1, 1)
  ) +
    patchwork::plot_annotation(
      caption = .fuente_ipe(),
      theme = tema_incore() + ggplot2::theme(
        plot.margin = ggplot2::margin(0, 0, 12, 0),
        plot.caption = ggplot2::element_text(
          margin = ggplot2::margin(t = 6, l = 28)
        )
      )
    )
  class(ficha) <- c("incore_ficha", class(ficha))
  ficha
}

# La ficha se diseñó para esta medida, en pulgadas. En un espacio menor sus textos se
# superponen, así que se dibuja completa y se reduce como una imagen.
.medida_ficha <- c(10, 8.6)

#' @export
print.incore_ficha <- function(x, newpage = TRUE, ...) {
  ficha <- x
  class(ficha) <- setdiff(class(ficha), "incore_ficha")
  if (isTRUE(newpage)) grid::grid.newpage()
  libre <- c(grid::convertWidth(grid::unit(1, "npc"), "in", valueOnly = TRUE),
             grid::convertHeight(grid::unit(1, "npc"), "in", valueOnly = TRUE))
  if (all(libre >= 0.92 * .medida_ficha) ||
        !requireNamespace("ragg", quietly = TRUE)) {
    print(ficha, newpage = FALSE)
    return(invisible(x))
  }
  destino <- grDevices::dev.cur()
  capturar <- ragg::agg_capture(width = .medida_ficha[1],
                                height = .medida_ficha[2], units = "in",
                                res = 220)
  captura <- grDevices::dev.cur()
  imagen <- tryCatch({
    print(ficha, newpage = FALSE)
    capturar()
  }, finally = {
    grDevices::dev.off(captura)
    grDevices::dev.set(destino)
  })
  escala <- min(libre / .medida_ficha)
  grid::grid.raster(imagen,
                    width = grid::unit(escala * .medida_ficha[1], "in"),
                    height = grid::unit(escala * .medida_ficha[2], "in"))
  invisible(x)
}

#' @export
plot.incore_ficha <- function(x, ...) print(x, ...)

# ggplot2::ggsave() dibuja con esta función.
#' @exportS3Method grid::grid.draw
grid.draw.incore_ficha <- function(x, recording = TRUE) {
  print(x, newpage = FALSE)
}

.sin_margen <- function(grafico) {
  patchwork::wrap_elements(full = grafico) +
    ggplot2::theme(plot.margin = ggplot2::margin())
}

# Puntajes, puestos y evolución que usan la ficha y el informe.
.datos_ficha <- function(region, edicion) {
  disponibles <- .ediciones_base()
  disponibles <- disponibles[disponibles <= edicion]
  gen <- .puestos_generales(disponibles)
  propio <- gen[gen$region == region, ]
  actual <- propio[propio$edicion == edicion, ]
  serie <- propio[propio$pilar_cod == "GEN", ]
  serie <- serie[order(serie$edicion), ]
  previa <- utils::tail(serie[serie$edicion < edicion, ], 1)
  list(region = region, edicion = edicion,
       total = length(unique(gen$region)),
       general = actual[actual$pilar_cod == "GEN", ],
       pilares = actual[actual$pilar_cod != "GEN", ],
       serie = serie, previa = if (nrow(previa)) previa else NULL)
}

# Cifras principales, con su rótulo.
.cifras_ficha <- function(x) {
  cifras <- data.frame(
    cifra = c(sprintf("%.2f", x$general$valor), as.character(x$general$puesto),
              sprintf("%.2f", x$general$promedio)),
    rotulo = c("Puntaje general, de\u00a00\u00a0a\u00a010",
               paste("Puesto entre las", x$total, "regiones"),
               "Promedio de las regiones")
  )
  if (!is.null(x$previa)) {
    cambio <- .con_signo(x$general$valor - x$previa$valor)
    cifras <- rbind(cifras, data.frame(
      cifra = cambio, rotulo = paste("Cambio desde la edición", x$previa$edicion)
    ))
  }
  cifras
}

.con_signo <- function(x) {
  texto <- sprintf("%+.2f", x)
  sub("-", "\u2212", ifelse(grepl("^[+-]0\\.00$", texto), "0.00", texto),
      fixed = TRUE)
}

.g_ficha_cifras <- function(x) {
  cifras <- .cifras_ficha(x)
  cifras$x <- seq(0, by = 0.245, length.out = nrow(cifras))
  cifras$rotulo <- stringr::str_wrap(cifras$rotulo, 18)
  tinta <- .color[["tinta"]]
  ggplot2::ggplot(cifras, ggplot2::aes(.data$x)) +
    ggplot2::annotate("text", 0, 0.97, label = x$region, hjust = 0, vjust = 1,
                      size = 11, family = .letra_titulo(), fontface = "bold",
                      colour = tinta) +
    ggplot2::annotate("text", 0, 0.62, hjust = 0, vjust = 1, size = 4,
                      label = paste("Índice de Competitividad Regional, INCORE",
                                    x$edicion),
                      family = .letra(), colour = tinta) +
    .g_texto(ggplot2::aes(y = 0.17, label = .data$cifra), hjust = 0, vjust = 0,
             size = 8, fontface = "bold", colour = tinta) +
    .g_texto(ggplot2::aes(y = 0.12, label = .data$rotulo), hjust = 0, vjust = 1,
             size = 3.1, lineheight = 1, colour = tinta) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE,
                             clip = "off") +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = .color[["franja"]],
                                              colour = NA),
      plot.margin = ggplot2::margin(18, 0, 16, 22)
    )
}

# Ubicación de la región en el país.
.g_ficha_mapa <- function(region, fondo = NA) {
  mapa <- incorer::peru_mapa
  mapa$propia <- mapa$region == region
  punto <- as.data.frame(.centros(mapa[mapa$propia, ]))
  names(punto)[1:2] <- c("x", "y")
  area <- as.numeric(sum(sf::st_area(sf::st_geometry(mapa)[mapa$propia])))
  mapita <- ggplot2::ggplot(mapa) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data$propia),
                     colour = .color[["franja"]], linewidth = 0.25) +
    # Las regiones de menos de 17 000 km2 se ubican por el anillo.
    if (area < 1.7e10) {
      ggplot2::geom_point(data = punto, ggplot2::aes(.data$x, .data$y),
                          shape = 21, size = 4.5, stroke = 0.7, fill = NA,
                          colour = .color[["magenta"]])
    }
  mapita +
    ggplot2::scale_fill_manual(
      values = c(`FALSE` = "#FFFFFF", `TRUE` = .color[["magenta"]]),
      guide = "none"
    ) +
    ggplot2::coord_sf(datum = NA, expand = FALSE, clip = "off") +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = fondo, colour = NA),
      plot.margin = ggplot2::margin(10, 20, 10, 0)
    )
}

.g_ficha_pilares_y_serie <- function(x) {
  patchwork::wrap_plots(.g_ficha_pilares(x$pilares), .g_ficha_general(x),
                        widths = c(1.25, 1))
}

.g_ficha_listas <- function(region, edicion, n, total) {
  patchwork::wrap_plots(.partes_listas(region, edicion, n, total))
}

# Los dos gráficos de indicadores, por separado.
.partes_listas <- function(region, edicion, n, total) {
  df <- .perfil_region(region, edicion)
  df <- df[!is.na(df$puesto) & !is.na(df$valor), ]
  df <- df[order(df$puesto, -df$puntaje), ]
  n <- min(n, floor(nrow(df) / 2))
  list(
    .g_ficha_indicadores(utils::head(df, n), total,
                         "Indicadores en los primeros puestos"),
    .g_ficha_indicadores(utils::tail(df, n)[rev(seq_len(n)), ], total,
                         "Indicadores en los últimos puestos")
  )
}

.tema_ficha <- function() {
  tema_incore(11) + ggplot2::theme(
    plot.title = ggplot2::element_text(size = 14,
                                       margin = ggplot2::margin(b = 3)),
    plot.subtitle = ggplot2::element_text(size = 9,
                                          margin = ggplot2::margin(b = 8)),
    plot.margin = ggplot2::margin(16, 22, 4, 22),
    panel.grid.major.y = ggplot2::element_blank()
  )
}

.g_ficha_pilares <- function(df) {
  df$nombre <- factor(.nombre_pilar(df$pilar_cod), rev(.nombre_pilar(.pilares)))
  tinta <- .color[["tinta"]]
  encabezado <- function(x, texto) {
    ggplot2::annotate("text", x, 6.75, label = texto, hjust = 1, size = 3,
                      family = .letra(), colour = .color[["tinta2"]])
  }
  ggplot2::ggplot(df, ggplot2::aes(y = .data$nombre)) +
    ggplot2::geom_segment(
      ggplot2::aes(x = .data$menor, xend = .data$mayor, yend = .data$nombre),
      linewidth = 3.4, colour = "#DDE2FC", lineend = "round"
    ) +
    ggplot2::geom_point(ggplot2::aes(.data$promedio), shape = 124, size = 4.6,
                        colour = .color[["oscuro"]]) +
    ggplot2::geom_point(ggplot2::aes(.data$valor), size = 4.2, shape = 21,
                        fill = .color[["magenta"]], colour = "white",
                        stroke = 0.9) +
    .g_texto(
      ggplot2::aes(11.9, label = sprintf("%.2f", .data$valor)), hjust = 1,
      size = 3.6, fontface = "bold", colour = tinta
    ) +
    .g_texto(ggplot2::aes(13.9, label = .data$puesto), hjust = 1, size = 3.6,
             colour = tinta) +
    encabezado(11.9, "Puntaje") +
    encabezado(13.9, "Puesto") +
    ggplot2::scale_x_continuous(breaks = seq(0, 10, 2)) +
    ggplot2::coord_cartesian(xlim = c(0, 13.9), ylim = c(0.5, 6.4),
                             expand = FALSE, clip = "off") +
    ggplot2::labs(
      title = "Puntaje por pilar", x = NULL, y = NULL,
      subtitle = "Franja: del menor al mayor puntaje regional. Línea: promedio"
    ) +
    .tema_ficha() +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(size = 10, hjust = 0),
      plot.margin = ggplot2::margin(16, 14, 4, 22)
    )
}

# Puntaje general de la región: su evolución o, en la primera edición, su lugar entre
# las demás.
.g_ficha_general <- function(x) {
  if (nrow(x$serie) > 1) return(.g_ficha_serie(x$serie, x$region))
  .g_ficha_orden(x$region, x$edicion)
}

.titulo_ficha_general <- function(x) {
  if (nrow(x$serie) > 1) return("Evolución del puntaje general")
  paste("Puntaje general de las", x$total, "regiones")
}

.g_ficha_orden <- function(region, edicion) {
  df <- .un_valor(.datos("puntaje", edicion, "GEN", "GEN"))
  df <- df[order(-df$valor), ]
  df$orden <- seq_len(nrow(df))
  df$propia <- df$region == region
  ggplot2::ggplot(df, ggplot2::aes(.data$orden, .data$valor)) +
    ggplot2::geom_col(ggplot2::aes(fill = .data$propia), width = 0.72) +
    ggplot2::geom_hline(yintercept = mean(df$valor), linewidth = 0.8,
                        linetype = "42", colour = .color[["tinta2"]]) +
    ggplot2::scale_fill_manual(
      values = c(`FALSE` = "#C3CBFA", `TRUE` = .color[["magenta"]]),
      guide = "none"
    ) +
    ggplot2::scale_x_continuous(
      breaks = c(1, seq(5, nrow(df), 5)),
      expand = ggplot2::expansion(mult = c(0.01, 0.02))
    ) +
    ggplot2::scale_y_continuous(
      limits = c(0, 10), breaks = seq(0, 10, 2),
      expand = ggplot2::expansion(mult = c(0, 0))
    ) +
    ggplot2::labs(
      title = paste("Puntaje general de las", nrow(df), "regiones"), x = NULL,
      y = NULL, subtitle = paste0("Barra destacada: ", region,
                                  ". Línea discontinua: promedio")
    ) +
    .tema_ficha() +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_line(colour = .color[["suave"]]),
      panel.grid.major.x = ggplot2::element_blank()
    )
}

.g_ficha_serie <- function(df, region) {
  limites <- .limites_puntaje(c(df$valor, df$promedio), aire = 0.4)
  extremos <- df[df$edicion %in% range(df$edicion), ]
  extremos$region <- NULL
  # El rótulo se aleja de la línea del promedio.
  extremos$lado <- ifelse(extremos$valor >= extremos$promedio, 1, -1)
  # El primero no debe tapar los números del eje.
  extremos$ajuste <- ifelse(extremos$edicion == min(df$edicion) & nrow(df) > 1,
                            0.1, 0.25)
  salto <- if (nrow(df) > 5) 3 else 1
  marcas <- df$edicion[(nrow(df) - seq_len(nrow(df))) %% salto == 0]
  ggplot2::ggplot(df, ggplot2::aes(.data$edicion)) +
    ggplot2::geom_line(ggplot2::aes(y = .data$promedio), linewidth = 0.8,
                       linetype = "42", colour = .color[["tinta2"]]) +
    ggplot2::geom_line(ggplot2::aes(y = .data$valor), linewidth = 1.3,
                       colour = .color[["magenta"]], lineend = "round",
                       linejoin = "round") +
    ggplot2::geom_point(
      data = extremos, ggplot2::aes(y = .data$valor), shape = 21, size = 3.4,
      fill = .color[["magenta"]], colour = "white", stroke = 0.9
    ) +
    .g_texto(
      data = extremos,
      ggplot2::aes(y = .data$valor, label = sprintf("%.2f", .data$valor),
                   vjust = ifelse(.data$lado > 0, -1.1, 2.1),
                   hjust = .data$ajuste),
      size = 3.6, fontface = "bold", colour = .color[["tinta"]]
    ) +
    ggplot2::scale_x_continuous(
      breaks = marcas, expand = ggplot2::expansion(mult = c(0.06, 0.1))
    ) +
    ggplot2::scale_y_continuous(limits = limites,
                                breaks = .marcas_puntaje(limites)) +
    ggplot2::labs(
      title = "Evolución del puntaje general", x = NULL, y = NULL,
      subtitle = paste0("Línea continua: ", region,
                        ". Línea discontinua: promedio")
    ) +
    .tema_ficha() +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_line(colour = .color[["suave"]]),
      panel.grid.major.x = ggplot2::element_blank()
    )
}

.g_ficha_indicadores <- function(df, total, titulo) {
  n <- nrow(df)
  df$fila <- rev(seq_len(n))
  df$nombre <- .cortar(.nombre_indicador(df$ind_cod), 30)
  df$texto <- .formato_valor(df$valor, df$unidad)
  inicio <- 0.52
  fin <- 0.8
  df$x <- inicio + (df$puesto - 1) / max(1, total - 1) * (fin - inicio)
  tinta <- .color[["tinta"]]
  rotulo <- function(x, texto, ajuste) {
    ggplot2::annotate("text", x, n + 0.85, label = texto, hjust = ajuste,
                      size = 3, family = .letra(),
                      colour = .color[["tinta2"]])
  }
  ggplot2::ggplot(df, ggplot2::aes(y = .data$fila)) +
    ggplot2::geom_hline(yintercept = seq_len(n) + 0.5, linewidth = 0.3,
                        colour = .color[["suave"]]) +
    ggplot2::annotate("segment", x = inicio, xend = fin, y = seq_len(n),
                      yend = seq_len(n), colour = "#DDE2FC", linewidth = 1.6,
                      lineend = "round") +
    ggplot2::geom_point(ggplot2::aes(.data$x), size = 7,
                        colour = .color[["magenta"]]) +
    .g_texto(ggplot2::aes(.data$x, label = .data$puesto), colour = "white",
             size = 3.1, fontface = "bold") +
    .g_texto(ggplot2::aes(0, label = .data$nombre), hjust = 0, size = 3.3,
             lineheight = 0.95, colour = tinta) +
    .g_texto(ggplot2::aes(1, label = .data$texto), hjust = 1, size = 3.5,
             fontface = "bold", colour = tinta) +
    rotulo((inicio + fin) / 2, paste("Puesto, de 1 a", total), 0.5) +
    rotulo(1, "Valor", 1) +
    ggplot2::coord_cartesian(xlim = c(0, 1), ylim = c(0.5, n + 1.1),
                             expand = FALSE, clip = "off") +
    ggplot2::scale_x_continuous(breaks = NULL) +
    ggplot2::scale_y_continuous(breaks = NULL) +
    ggplot2::labs(title = titulo, x = NULL, y = NULL) +
    .tema_ficha()
}

#' Informe de una región
#'
#' Genera un documento con las cifras principales de la región, su puntaje y
#' puesto en cada pilar, el detalle de los 42 indicadores y las regiones con un
#' perfil similar.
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
informe_region <- function(region, edicion = NULL, archivo = NULL,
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
  carpetas <- system.file(c("informe", "explorador/fuentes"),
                          package = "incorer")
  file.copy(list.files(carpetas, full.names = TRUE), taller)
  datos <- function(...) {
    c(rbind("--metadata", paste0(names(c(...)), "=", c(...))))
  }
  titulo <- paste0(region, ", INCORE ", edicion)
  formato <- if (extension == "html") {
    # El título va en la cabecera del documento, no en la que agrega pandoc.
    rmarkdown::html_document(theme = NULL, css = "informe.css",
                             self_contained = TRUE, mathjax = NULL,
                             highlight = NULL,
                             pandoc_args = datos(pagetitle = titulo))
  } else {
    rmarkdown::word_document(
      reference_docx = "referencia.docx",
      pandoc_args = datos(
        title = region,
        subtitle = paste("Índice de Competitividad Regional, INCORE", edicion)
      )
    )
  }

  # Los gráficos del informe usan siempre las letras del paquete, si se pueden
  # dibujar, sin cambiar las de la sesión.
  previas <- options("incorer.letra", "incorer.letra_titulo",
                     "incorer.tamano_fijo")
  on.exit(options(previas), add = TRUE)
  options(incorer.tamano_fijo = TRUE)
  con_letras <- requireNamespace("ragg", quietly = TRUE) &&
    requireNamespace("systemfonts", quietly = TRUE)
  letras_incore(con_letras)
  rmarkdown::render(
    file.path(taller, "region.Rmd"), output_format = formato,
    output_file = file.path(carpeta, basename(archivo)),
    params = list(region = region, edicion = edicion,
                  dispositivo = if (con_letras) "ragg_png" else "png"),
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

# Tablas y cabecera del informe en HTML ------------------------------------------

.html <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

.html_cabecera <- function(region, edicion) {
  cifras <- .cifras_ficha(.datos_ficha(region, edicion))
  paste0(
    "<header class=\"cabecera\"><div><h1>", .html(region), "</h1>",
    "<p>Índice de Competitividad Regional, INCORE ", edicion, "</p>",
    "<p class=\"fuente\">", .html(.fuente_ipe()), "</p>",
    "<dl>", paste0("<div><dt>", .html(cifras$rotulo), "</dt><dd>",
                   .html(cifras$cifra), "</dd></div>", collapse = ""),
    "</dl></div>"
  )
}

# Celda con el puntaje y una barra de 0 a 10. El largo sale del texto que se lee.
.html_barra <- function(texto) {
  largo <- suppressWarnings(as.numeric(texto)) * 10
  ifelse(is.na(largo), .html(texto), sprintf(
    "<span class=\"barra\"><i style=\"width:%.1f%%\"></i></span>%s", largo, texto
  ))
}

.html_tabla <- function(tabla, clase = "", alinear = NULL, titulo = NULL) {
  derecha <- if (is.null(alinear)) seq_along(tabla) > 1 else alinear == "r"
  marca <- ifelse(derecha, " class=\"num\"", "")
  filas <- vapply(seq_len(nrow(tabla)), function(i) {
    celdas <- vapply(tabla, function(x) as.character(x[[i]]), character(1))
    celdas[is.na(celdas)] <- "s. d."
    primera <- paste0("<th scope=\"row\">", celdas[1], "</th>")
    paste0("<tr>", primera, paste0("<td", marca[-1], ">", celdas[-1], "</td>",
                                   collapse = ""), "</tr>")
  }, character(1))
  # Como bloque literal: pandoc interpreta de otro modo las celdas con "s. d.".
  paste0(
    "\n```{=html}\n<div class=\"tabla\"><table class=\"", clase, "\">",
    if (!is.null(titulo)) paste0("<caption>", .html(titulo), "</caption>"),
    "<thead><tr>",
    paste0("<th scope=\"col\"", marca, ">", .html(names(tabla)), "</th>",
           collapse = ""),
    "</tr></thead><tbody>", paste(filas, collapse = ""),
    "</tbody></table></div>\n```\n"
  )
}

.html_pilares <- function(region, edicion) {
  tabla <- .resumen_pilares(region, edicion)
  tabla$Pilar <- .html(tabla$Pilar)
  tabla$Puntaje <- .html_barra(tabla$Puntaje)
  .html_tabla(tabla, "pilares")
}

.html_indicadores <- function(region, edicion, pilar) {
  tabla <- .detalle_indicadores(region, edicion, pilar)
  tabla$Indicador <- paste0(.html(tabla$Indicador), "<small>",
                            .html(tabla$Unidad), "</small>")
  tabla$Unidad <- NULL
  tabla$Valor <- .html(tabla$Valor)
  tabla$Puntaje <- .html_barra(tabla$Puntaje)
  .html_tabla(tabla, "indicadores")
}

.html_similares <- function(tabla) {
  tabla[-1] <- lapply(tabla[-1], function(x) sprintf("%.2f", x))
  tabla[[1]] <- .html(tabla[[1]])
  .html_tabla(tabla, "similares")
}

# Resumen escrito de una región, con las mismas oraciones que IncoreR Web.
.texto_resumen <- function(region, edicion) {
  pilares <- .datos_ficha(region, edicion)$pilares
  pilares <- pilares[match(.pilares, pilares$pilar_cod), ]
  unir <- function(puesto) {
    x <- .nombre_pilar(pilares$pilar_cod[pilares$puesto %in% puesto])
    if (length(x) < 2) return(x)
    ultimo <- x[length(x)]
    paste(paste(x[-length(x)], collapse = ", "),
          if (startsWith(ultimo, "I")) "e" else "y", ultimo)
  }
  mejor <- min(pilares$puesto, na.rm = TRUE)
  peor <- max(pilares$puesto, na.rm = TRUE)
  texto <- if (mejor == peor) {
    paste0("Ocupa el puesto ", mejor, " en todos los pilares.")
  } else {
    paste0("Su mejor puesto por pilar es el ", mejor, ", en ", unir(mejor),
           ", y el más bajo es el ", peor, ", en ", unir(peor), ".")
  }

  desde <- min(.ediciones_base())
  if (desde == edicion) return(texto)
  antes <- .pilares_coherentes(desde)
  ahora <- .pilares_coherentes(edicion)
  if (!region %in% rownames(antes$puntajes)) return(texto)
  aporte <- (ahora$puntajes[region, ] - antes$puntajes[region, ]) /
    length(.pilares)
  total <- sum(aporte)
  if (abs(total) < 0.005) {
    return(paste0(texto, " Su puntaje general es el mismo que en ", desde, "."))
  }
  mayor <- if (total > 0) which.max(aporte) else which.min(aporte)
  paste0(texto, " Desde ", desde, ", su puntaje general ",
         if (total > 0) "subió " else "bajó ", sprintf("%.2f", abs(total)),
         " puntos, y el pilar que más ",
         if (total > 0) "aportó al aumento" else "influyó en la baja", " fue ",
         .nombre_pilar(names(aporte)[mayor]), " (",
         sprintf("%+.2f", aporte[mayor]), "). El aporte es un cálculo propio.")
}
