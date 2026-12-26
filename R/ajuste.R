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
    class(plot) <- c("incore_grafico", class(plot))
  }
  plot
}

#' @exportS3Method ggplot2::ggplot_build
ggplot_build.incore_grafico <- function(plot, ...) {
  class(plot) <- setdiff(class(plot), "incore_grafico")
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
  plot$theme <- marcar(tema, c("axis.text.x", "axis.text.y", "axis.text.x.top"),
                       "incore_rotulos")
  ggplot2::ggplot_build(plot)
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

.puntos <- function(x, lado = c("ancho", "alto")) {
  convertir <- if (match.arg(lado) == "ancho") grid::convertWidth else
    grid::convertHeight
  convertir(x, "pt", valueOnly = TRUE)
}

.ancho_texto <- function(texto, gp) {
  .puntos(grid::grobWidth(grid::textGrob(texto, gp = gp)))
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
  if (n < 2 || is.expression(texto$label)) return(x)
  gp <- texto$gp
  uno <- function(f) {
    vapply(as.character(texto$label), function(r) f(grid::textGrob(r, gp = gp)), 0)
  }
  cabe <- 1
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
    x$children[[1]]$gp$fontsize <- max(gp$fontsize * cabe, 5)
  }
  x
}
