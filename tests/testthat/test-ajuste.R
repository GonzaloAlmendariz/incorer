# El título y la fuente deben caber en el ancho real del gráfico.

.en_archivo <- function(grafico, ancho, alto) {
  archivo <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(archivo, width = ancho, height = alto)
  on.exit(grDevices::dev.off())
  dibujo <- ggplot2::ggplotGrob(grafico)
  grid::grid.draw(dibujo)
  grid::grid.force()
  textos <- grid::grid.get("text", grep = TRUE, global = TRUE)
  do.call(rbind, lapply(textos, function(g) {
    data.frame(texto = as.character(g$label), cuerpo = g$gp$fontsize[1])
  }))
}

test_that("los párrafos se reparten según el ancho", {
  usar_base_sintetica()
  largo <- paste(rep("palabra", 14), collapse = " ")
  g <- general_barras(2025) + ggplot2::labs(subtitle = largo)
  ancho <- .en_archivo(g, 14, 7)
  angosto <- .en_archivo(g, 5, 7)
  expect_true(largo %in% ancho$texto)
  expect_false(largo %in% angosto$texto)
  expect_true(largo %in% gsub("\n", " ", angosto$texto))
})

test_that("los rótulos del eje se reducen si no caben", {
  usar_base_sintetica()
  g <- general_barras(2025)
  cuerpo <- function(alto) {
    x <- .en_archivo(g, 8, alto)
    x$cuerpo[x$texto == "Cusco"][1]
  }
  expect_lt(cuerpo(2.5), cuerpo(9))
})

test_that("el tema se puede cambiar después", {
  usar_base_sintetica()
  g <- general_barras(2025) +
    ggplot2::theme(plot.title = ggplot2::element_text(size = 31))
  x <- .en_archivo(g, 9, 7)
  expect_true(31 %in% x$cuerpo)
  expect_s3_class(g, "ggplot")
})

test_that("un mapa acercado no sale de su recuadro", {
  usar_base_sintetica()
  recorte <- function(...) general_mapa(2025, ...)$coordinates$clip
  expect_identical(recorte(zoom = TRUE), "on")
  expect_identical(recorte(zoom = FALSE), "off")
})

test_that("los rótulos del mapa se reducen con él", {
  usar_base_sintetica()
  g <- general_mapa(2025)
  cuerpo <- function(ancho, alto) {
    x <- .en_archivo(g, ancho, alto)
    x$cuerpo[grepl("^Tumbes", x$texto)][1]
  }
  expect_lt(cuerpo(6, 4), cuerpo(9, 7))
  expect_equal(cuerpo(9, 7), cuerpo(12, 10))
})
