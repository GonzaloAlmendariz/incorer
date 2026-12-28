# Textos que se adaptan al tamaño del gráfico ------------------------------------
#
# ggplot2 no corta los títulos ni reduce los rótulos de los ejes, así que en un
# panel pequeño el título y la fuente quedaban incompletos y los nombres de las 25
# regiones se superponían. El tamaño real solo se conoce al dibujar, por eso el
# ajuste ocurre en los métodos de grid.

# El ajuste se aplica al construir el gráfico, cuando ya se sumaron todos los temas.
# Así `+ theme(plot.title = element_text(...))` funciona igual que siempre.

#' @exportS3Method ggplot2::ggplot_add
ggplot_add.incore_tema <- function(object, plot, ...) {
  class(object) <- setdiff(class(object), "incore_tema")
  plot <- plot + object
  if (!inherits(plot, "incore_grafico")) {
    if (is.null(plot$labels$alt) && .ggplot2_4()) plot <- plot + ggplot2::labs(alt = .texto_alternativo)
    class(plot) <- c("incore_grafico", class(plot))
  }
  plot
}

#' @exportS3Method ggplot2::ggplot_build
ggplot_build.incore_grafico <- function(plot, ...) {
  class(plot) <- setdiff(class(plot), "incore_grafico")
  plot <- .a_escala(plot, .escala_dispositivo(.filas_paneles(plot),
                                              mapa = inherits(plot$coordinates, "CoordSf")))
  tema <- plot$theme
  marcar <- function(tema, partes, clase) {
    for (parte in partes) {
      if (inherits(tema[[parte]], "element_text")) {
        class(tema[[parte]]) <- c(clase, class(tema[[parte]]))
      }
    }
    tema
  }
  tema <- marcar(tema, c("plot.title", "plot.subtitle", "plot.caption"),
                 "incore_parrafo")
  plot$theme <- marcar(tema, c("axis.text.x", "axis.text.y", "axis.text.x.top",
                               "axis.title.x", "axis.title.y", "strip.text",
                               "strip.text.x"),
                       "incore_rotulos")
  if (!inherits(plot$facet, "FacetNull")) {
    plot$theme <- marcar(plot$theme, "axis.text.x", "incore_borde")
  }
  hecho <- ggplot2::ggplot_build(plot)
  filas <- .filas_leyenda(hecho$plot, plot$guides)
  if (!length(filas)) return(hecho)
  ggplot2::ggplot_build(plot + do.call(ggplot2::guides, filas))
}

# En un panel pequeño, como el de RStudio en una laptop, los textos de tamaño fijo
# dejan poco espacio a los datos. Si el área es menor que la de estas pulgadas, la
# letra, los puntos y las líneas se reducen en la misma proporción. Un gráfico ancho y
# bajo con pocas filas no cambia. informe_region() la desactiva, porque sus gráficos ya
# están hechos para su tamaño.
.medida_minima <- c(ancho = 5.8, alto = 5.2)

# Los paneles con escala y unidad propias, como los de valor_dispersion(), llevan
# varios renglones cada uno y necesitan un alto mínimo por fila.
.filas_paneles <- function(plot) {
  columnas <- plot$facet$params$ncol
  if (!isTRUE(plot$facet$params$free$y) || is.null(columnas) ||
      is.null(plot$data$panel)) {
    return(0)
  }
  ceiling(length(unique(plot$data$panel)) / columnas)
}

.escala_dispositivo <- function(filas = 0, mapa = FALSE) {
  if (grDevices::dev.cur() == 1L || isTRUE(getOption("incorer.tamano_fijo"))) {
    return(1)
  }
  medida <- grDevices::dev.size("in")
  necesario <- if (filas > 0) 1 + 1.15 * filas else 0
  if (medida[2] < necesario - 0.05) {
    message("El gráfico tiene ", filas, " filas de paneles y puede quedar apretado. ",
            "Se lee mejor con un alto de ", format(ceiling(necesario * 2) / 2),
            " pulgadas o más.")
  }
  por_area <- sqrt(prod(medida) / prod(.medida_minima))
  por_filas <- if (filas > 0) medida[2] / (1.2 + 1.2 * filas) else 1
  # El tamaño del mapa depende del alto, y la leyenda ocupa el espacio que deja al norte.
  por_alto <- if (mapa) medida[2] / 4.8 else 1
  max(0.55, min(1, max(0.6, por_area), por_filas, por_alto))
}

.reemplazar_escala <- function(plot, original, escala) {
  paleta <- original$palette
  nueva <- original$clone()
  nueva$palette <- function(...) paleta(...) * escala
  suppressMessages(plot + nueva)
}

.a_escala <- function(plot, escala) {
  if (escala >= 1) return(plot)
  letra <- ggplot2::calc_element("text", ggplot2::theme_get() + plot$theme)$size
  tema <- list(text = ggplot2::element_text(size = letra * escala))
  # Los tamaños relativos siguen a `text`. Los fijados en puntos se reducen aparte.
  for (parte in names(plot$theme)) {
    elemento <- plot$theme[[parte]]
    if (parte != "text" && inherits(elemento, "element_text") &&
        is.numeric(elemento$size) && !inherits(elemento$size, "rel")) {
      tema[[parte]] <- ggplot2::element_text(size = elemento$size * escala)
    } else if (parte %in% c("legend.key.size", "legend.key.width",
                            "legend.key.height", "legend.key.spacing.x",
                            "panel.spacing", "panel.spacing.x",
                            "panel.spacing.y") &&
               grid::is.unit(elemento)) {
      tema[[parte]] <- elemento * escala
    }
  }
  plot$theme <- plot$theme + do.call(ggplot2::theme, tema)
  plot$layers <- lapply(plot$layers, function(capa) {
    if (isTRUE(capa$letra_propia)) return(capa)
    fijos <- capa$aes_params
    for (n in intersect(names(fijos), c("size", "linewidth", "stroke"))) {
      if (is.numeric(fijos[[n]])) fijos[[n]] <- fijos[[n]] * escala
    }
    ggplot2::ggproto(NULL, capa, aes_params = fijos)
  })
  for (estetica in c("size", "linewidth")) {
    escala_capa <- plot$scales$get_scales(estetica)
    if (is.null(escala_capa) || !escala_capa$is_discrete()) next
    plot <- .reemplazar_escala(plot, escala_capa, escala)
  }
  .reducir_barra(plot, escala)
}

# La barra de color lleva sus medidas en la guía y no en el tema.
.reducir_barra <- function(plot, escala) {
  original <- plot$scales$get_scales("fill")
  medidas  <- c("legend.key.width", "legend.key.height")
  guia     <- original$guide
  if (!inherits(guia, "GuideColourbar") ||
      !all(vapply(medidas, function(x) grid::is.unit(guia$params$theme[[x]]), logical(1)))) {
    return(plot)
  }
  params <- guia$params
  params$theme <- params$theme + ggplot2::theme(
    legend.key.width  = params$theme$legend.key.width * escala,
    legend.key.height = params$theme$legend.key.height * escala
  )
  nueva       <- original$clone()
  nueva$guide <- ggplot2::ggproto(NULL, guia, params = params)
  suppressMessages(plot + nueva)
}

# Una leyenda horizontal más ancha que el gráfico se reparte en filas. Su tamaño se
# estima con el del dispositivo abierto, que ya es el definitivo al imprimir.
.filas_leyenda <- function(plot, guias = plot$guides) {
  if (grDevices::dev.cur() == 1L) return(list())
  tema <- ggplot2::theme_get() + plot$theme
  if (!isTRUE(tema$legend.position %in% c("top", "bottom"))) return(list())
  letra <- ggplot2::calc_element("legend.text", tema)$size
  libre <- grDevices::dev.size("in")[1] * 72.27 - .margen_lados
  salida <- list()
  for (estetica in c("colour", "fill")) {
    escala <- plot$scales$get_scales(estetica)
    if (is.null(escala) || !escala$is_discrete()) next
    # Al construir el gráfico se pierden las guías que se pidieron ocultar.
    guia <- guias$guides[[estetica]]
    if (is.null(guia)) guia <- plot$guides$guides[[estetica]]
    if (is.null(guia)) guia <- escala$guide
    if (identical(guia, "none") || inherits(guia, "GuideNone")) next
    rotulos <- as.character(unlist(escala$get_labels()))
    if (length(rotulos) < 2) next
    largo <- sum(nchar(rotulos) * letra * 0.56 + 40)
    if (largo <= libre) next
    filas <- min(ceiling(largo / libre), length(rotulos))
    if (inherits(guia, "GuideLegend")) {
      if (!is.null(guia$params$nrow) || !is.null(guia$params$ncol)) next
      parametros <- guia$params
      parametros$nrow <- filas
      salida[[estetica]] <- ggplot2::ggproto(NULL, guia, params = parametros)
    } else {
      salida[[estetica]] <- ggplot2::guide_legend(nrow = filas)
    }
  }
  salida
}

#' @exportS3Method ggplot2::element_grob
element_grob.incore_parrafo <- function(element, label = "", ...) {
  class(element) <- setdiff(class(element), "incore_parrafo")
  dibujo <- ggplot2::element_grob(element, label = label, ...)
  if (!length(label) || !is.character(label) || inherits(dibujo, "zeroGrob")) {
    return(dibujo)
  }
  rehacer <- function(texto) {
    ggplot2::element_grob(element, label = texto, ...)
  }
  grid::gTree(original = dibujo, etiqueta = label, rehacer = rehacer,
              medida = new.env(parent = emptyenv()), cl = "incore_parrafo_grob")
}

#' @exportS3Method ggplot2::element_grob
element_grob.incore_rotulos <- function(element, ...) {
  class(element) <- setdiff(class(element), "incore_rotulos")
  dibujo <- ggplot2::element_grob(element, ...)
  if (inherits(dibujo, "titleGrob")) {
    class(dibujo) <- c("incore_rotulos_grob", class(dibujo))
  }
  dibujo
}

# Con varios paneles en una fila, el último año de uno y el primero del siguiente se
# tocan. Los de los extremos se acercan al centro de su panel.
#' @exportS3Method ggplot2::element_grob
element_grob.incore_borde <- function(element, ...) {
  class(element) <- setdiff(class(element), "incore_borde")
  dibujo <- ggplot2::element_grob(element, ...)
  if (inherits(dibujo, "titleGrob")) {
    class(dibujo) <- c("incore_borde_grob", class(dibujo))
  }
  dibujo
}

#' @exportS3Method grid::makeContent
makeContent.incore_borde_grob <- function(x) {
  class(x) <- setdiff(class(x), "incore_borde_grob")
  x <- grid::makeContent(x)
  texto <- x$children[[1]]
  n <- length(texto$label)
  if (n < 2 || is.expression(texto$label) || length(texto$x) != n ||
      texto$rot[1] %% 180 != 0) {
    return(x)
  }
  mitad <- vapply(as.character(texto$label), .ancho_texto, 0, texto$gp) / 2
  lugar <- grid::convertX(texto$x, "pt", valueOnly = TRUE)
  # Hasta 2 puntos fuera del panel, para que quede espacio entre un panel y otro
  borde <- .puntos(grid::unit(1, "npc")) + 2
  x$children[[1]]$x <- grid::unit(pmin(pmax(lugar, mitad - 2), borde - mitad), "pt")
  x
}

.puntos <- function(x, lado = c("ancho", "alto")) {
  convertir <- if (match.arg(lado) == "ancho") grid::convertWidth else
    grid::convertHeight
  convertir(x, "pt", valueOnly = TRUE)
}

.ancho_texto <- function(texto, gp) {
  .puntos(grid::grobWidth(grid::textGrob(texto, gp = gp)))
}

# Reduce la letra hasta que quepa en `libre` puntos. El alto de los renglones no
# cambia, porque algunos reservan espacio para otro texto.
.reducir <- function(texto, libre) {
  largo <- .ancho_texto(texto$label, texto$gp)
  if (!is.finite(libre) || libre <= 0 || largo <= libre) return(texto)
  escala <- max(libre / largo, 0.65)
  alto <- if (is.null(texto$gp$lineheight)) 1.2 else texto$gp$lineheight
  texto$gp$fontsize <- texto$gp$fontsize * escala
  texto$gp$lineheight <- alto / escala
  texto
}

# Un texto que no pasa del ancho de su panel, como la unidad de cada indicador
.g_texto_panel <- function(...) {
  capa <- .g_texto(...)
  capa$geom <- ggplot2::ggproto(
    NULL, ggplot2::GeomText,
    draw_panel = function(...) {
      texto <- ggplot2::GeomText$draw_panel(...)
      grid::gTree(texto = texto, cl = "incore_panel_grob")
    }
  )
  capa
}

#' @exportS3Method grid::makeContent
makeContent.incore_panel_grob <- function(x) {
  texto <- .reducir(x$texto, .puntos(grid::unit(1, "npc")))
  grid::setChildren(x, grid::gList(texto))
}

# Rótulos junto a un dato, como el valor al final de una barra. Se reducen si salen
# del panel o si se superponen con el de la fila vecina.
.g_texto_dentro <- function(...) {
  capa <- .g_texto(...)
  capa$geom <- ggplot2::ggproto(
    NULL, ggplot2::GeomText,
    draw_panel = function(...) {
      texto <- ggplot2::GeomText$draw_panel(...)
      if (!inherits(texto, "text")) return(texto)
      grid::gTree(texto = texto, cl = "incore_dentro_grob")
    }
  )
  capa
}

#' @exportS3Method grid::makeContent
makeContent.incore_dentro_grob <- function(x) {
  texto <- x$texto
  n <- length(texto$label)
  propio <- function(v, i) v[(i - 1) %% length(v) + 1]
  largo <- vapply(seq_len(n), function(i) {
    .ancho_texto(texto$label[i], structure(lapply(texto$gp, propio, i),
                                           class = "gpar"))
  }, numeric(1))
  lugar <- grid::convertX(texto$x, "pt", valueOnly = TRUE)
  ajuste <- rep_len(texto$hjust, n)
  borde <- .puntos(grid::unit(1, "npc"))
  derecha <- (borde - lugar) / (largo * (1 - ajuste))
  izquierda <- lugar / (largo * ajuste)
  filas <- diff(sort(unique(round(grid::convertY(texto$y, "pt", valueOnly = TRUE), 1))))
  cabe <- c(derecha[ajuste < 1], izquierda[ajuste > 0],
            min(filas, Inf) / max(texto$gp$fontsize), 1)
  escala <- max(min(cabe[is.finite(cabe) & cabe > 0]), 0.5)
  texto$gp$fontsize <- texto$gp$fontsize * escala
  grid::setChildren(x, grid::gList(texto))
}

# Marcas que ocupan una fila cada una, como la franja y el punto de una región. No
# pasan de `parte` del alto de su fila.
.en_su_fila <- function(capa, filas, parte = 0.72) {
  original <- capa$geom
  capa$geom <- ggplot2::ggproto(
    NULL, original,
    # Sin esto, ggplot2 no pasa los argumentos propios del geom, como `lineend`.
    parameters = function(self, extra = FALSE) original$parameters(extra),
    draw_panel = function(self, ...) {
      grid::gTree(marca = original$draw_panel(...), filas = filas, parte = parte,
                  cl = "incore_fila_grob")
    }
  )
  capa
}

#' @exportS3Method grid::makeContent
makeContent.incore_fila_grob <- function(x) {
  libre <- x$parte * .puntos(grid::unit(1, "npc"), "alto") / x$filas
  marca <- x$marca
  if (inherits(marca, "points")) {
    marca$gp$fontsize <- pmin(marca$gp$fontsize, libre * 1.3)
  } else if (!is.null(marca$gp$lwd)) {
    # lwd se mide en 1/96 de pulgada
    marca$gp$lwd <- pmin(marca$gp$lwd, libre * 96 / 72.27)
  }
  grid::setChildren(x, grid::gList(marca))
}

# El nombre y el dato al final de cada línea, con la misma regla
.g_repel_dentro <- function(...) {
  capa <- .g_repel(...)
  original <- capa$geom
  capa$geom <- ggplot2::ggproto(
    NULL, original,
    # Sin esto, ggplot2 no pasa los argumentos propios del geom, como `lineend`.
    parameters = function(self, extra = FALSE) original$parameters(extra),
    draw_panel = function(self, ...) {
      dibujo <- original$draw_panel(...)
      class(dibujo) <- c("incore_repel_grob", class(dibujo))
      dibujo
    }
  )
  capa
}

#' @exportS3Method grid::makeContent
makeContent.incore_repel_grob <- function(x) {
  class(x) <- setdiff(class(x), "incore_repel_grob")
  filas <- x$data
  if (is.null(filas$size)) return(grid::makeContent(x))
  largo <- vapply(seq_along(x$lab), function(i) {
    .ancho_texto(x$lab[i], grid::gpar(
      fontsize = filas$size[i] * ggplot2::.pt, fontfamily = filas$family[i],
      fontface = filas$fontface[i]
    ))
  }, numeric(1))
  mover <- if (is.null(filas$nudge_x)) 0 else filas$nudge_x
  # Margen que ggrepel deja alrededor de cada rótulo
  libre <- (1 - filas$x - mover) * .puntos(grid::unit(1, "npc")) - 8
  x$data$size <- filas$size * min(1, max(min(libre / largo), 0.55))
  grid::makeContent(x)
}

# Los rótulos de un mapa se ubican en proporción a su tamaño. Si el mapa se
# dibuja en menos de 4.3 pulgadas, la letra se reduce con él.
.g_texto_mapa <- function(...) {
  capa <- .g_texto_escala(..., pulgadas = 4.3, por_ancho = 0.7)
  capa$letra_propia <- TRUE
  capa
}

# La letra se reduce si el panel mide menos de `pulgadas`. `por_ancho` es el peso del
# ancho frente al alto, y con 0 solo cuenta el alto.
.g_texto_escala <- function(..., pulgadas, por_ancho = 0) {
  capa <- .g_texto(...)
  capa$geom <- ggplot2::ggproto(
    NULL, ggplot2::GeomText,
    draw_panel = function(...) {
      texto <- ggplot2::GeomText$draw_panel(...)
      grid::gTree(texto = texto, pulgadas = pulgadas, por_ancho = por_ancho,
                  cl = "incore_escala_grob")
    }
  )
  capa
}

#' @exportS3Method grid::makeContent
makeContent.incore_escala_grob <- function(x) {
  alto <- .puntos(grid::unit(1, "npc"), "alto")
  ancho <- .puntos(grid::unit(1, "npc"))
  escala <- max(alto, x$por_ancho * ancho) / (x$pulgadas * 72.27)
  texto <- x$texto
  texto$gp$fontsize <- texto$gp$fontsize * min(1, max(escala, 0.7))
  grid::setChildren(x, grid::gList(texto))
}

# Conserva los renglones que ya caben. Si alguno no cabe, reparte todo el texto.
.en_renglones <- function(texto, ancho, gp) {
  renglones <- strsplit(texto, "\n", fixed = TRUE)[[1]]
  if (!length(renglones) || all(vapply(renglones, .ancho_texto, 0, gp) <= ancho)) {
    return(texto)
  }
  palabras <- strsplit(paste(renglones, collapse = " "), " +")[[1]]
  salida <- palabras[1]
  for (p in palabras[-1]) {
    junto <- paste(salida[length(salida)], p)
    if (.ancho_texto(junto, gp) <= ancho) {
      salida[length(salida)] <- junto
    } else {
      salida <- c(salida, p)
    }
  }
  paste(salida, collapse = "\n")
}

# Márgenes izquierdo y derecho de tema_incore()
.margen_lados <- 34

#' @exportS3Method grid::heightDetails
heightDetails.incore_parrafo_grob <- function(x) {
  ancho <- .puntos(grid::unit(1, "npc")) - .margen_lados
  x$medida$ancho <- ancho
  gp <- x$original$children[[1]]$gp
  x$medida$texto <- .en_renglones(x$etiqueta, ancho, gp)
  alto <- .puntos(grid::grobHeight(x$rehacer(x$medida$texto)), "alto")
  grid::unit(alto, "pt")
}

#' @exportS3Method grid::widthDetails
widthDetails.incore_parrafo_grob <- function(x) grid::grobWidth(x$original)

#' @exportS3Method grid::makeContent
makeContent.incore_parrafo_grob <- function(x) {
  texto <- if (is.null(x$medida$texto)) x$etiqueta else x$medida$texto
  dibujo <- x$rehacer(texto)
  # En un mapa, o al unir varios gráficos, el espacio puede ser menor que el previsto.
  libre <- .puntos(grid::unit(1, "npc"))
  gp <- dibujo$children[[1]]$gp
  largo <- .ancho_texto(texto, gp)
  sobra <- if (is.null(x$medida$ancho)) 0 else (x$medida$ancho - libre) / 2
  borde <- grid::convertX(grid::deviceLoc(grid::unit(0, "npc"),
                                          grid::unit(0, "npc"))$x,
                          "pt", valueOnly = TRUE)
  if (sobra > 1 && abs(borde - .margen_lados / 2 - sobra) < 3) {
    # Un mapa va centrado: el texto empieza en el borde izquierdo y usa todo el ancho.
    dibujo$children[[1]]$x <- dibujo$children[[1]]$x - grid::unit(sobra, "pt")
  } else if (largo > libre && libre > 0) {
    dibujo$children[[1]]$gp$fontsize <- gp$fontsize * max(0.6, libre / largo)
  }
  grid::setChildren(x, grid::gList(dibujo))
}

#' @exportS3Method grid::makeContent
makeContent.incore_rotulos_grob <- function(x) {
  texto <- x$children[[1]]
  n <- length(texto$label)
  if (!n || is.expression(texto$label)) return(x)
  gp <- texto$gp
  uno <- function(f) {
    vapply(as.character(texto$label), function(r) f(grid::textGrob(r, gp = gp)), 0)
  }
  cabe <- 1
  if (n == 1) {
    # El título de un eje o de un panel, frente al largo de su espacio.
    vertical <- texto$rot[1] %% 180 == 90
    libre <- .puntos(grid::unit(1, "npc"), if (vertical) "alto" else "ancho")
    x$children[[1]] <- .reducir(texto, libre)
    return(x)
  }
  alturas <- grid::convertY(texto$y, "pt", valueOnly = TRUE)
  if (length(unique(alturas)) == n) {
    lugar <- alturas
    renglones <- lengths(strsplit(as.character(texto$label), "\n", fixed = TRUE))
    alto <- max(gp$fontsize * (0.85 + (pmax(renglones, 1) - 1) * 1.1))
    cabe <- min(diff(sort(lugar))) / alto
  } else if (length(texto$x) == n && texto$rot[1] %% 180 == 0) {
    lugar <- grid::convertX(texto$x, "pt", valueOnly = TRUE)
    ancho <- max(uno(function(g) .puntos(grid::grobWidth(g))))
    cabe <- min(diff(sort(lugar))) / (ancho + 3)
  }
  if (is.finite(cabe) && cabe > 0 && cabe < 1) {
    x$children[[1]]$gp$fontsize <- max(gp$fontsize * cabe, 4)
  }
  x
}
