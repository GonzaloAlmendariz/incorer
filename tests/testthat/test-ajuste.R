# El título y la fuente deben caber en el ancho real del gráfico.

.en_archivo <- function(grafico, ancho, alto) {
  archivo <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(archivo, width = ancho, height = alto)
  on.exit(grDevices::dev.off())
  dibujo <- ggplot2::ggplotGrob(grafico)
  grid::grid.draw(dibujo)
  grid::grid.force()
  # Los rótulos de ggrepel están dentro de otro objeto y se piden aparte.
  textos <- c(grid::grid.get("text", grep = TRUE, global = TRUE),
              grid::grid.get("^textrepelgrob", grep = TRUE, global = TRUE))
  textos <- Filter(function(g) length(g$label) > 0, textos)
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

test_that("los rótulos junto a un dato no salen del gráfico", {
  usar_base_sintetica()
  cuerpo <- function(g, patron, ancho, alto) {
    x <- .en_archivo(g, ancho, alto)
    x$cuerpo[grepl(patron, x$texto)][1]
  }
  puestos <- general_puestos(c(2024, 2025))
  expect_lt(cuerpo(puestos, "^Lima Provincias", 4, 4),
            cuerpo(puestos, "^Lima Provincias", 10, 9))
  serie <- general_largo(c(2024, 2025), regiones = c("Lima Provincias", "Puno"))
  expect_lt(cuerpo(serie, "^Lima Provincias", 3.5, 4),
            cuerpo(serie, "^Lima Provincias", 10, 7))
})

test_that("una leyenda larga se reparte en filas", {
  usar_base_sintetica()
  g <- general_radar(2025, regiones = c("Lima Provincias", "Madre de Dios",
                                        "Huancavelica", "La Libertad"))
  filas <- function(ancho) {
    archivo <- withr::local_tempfile(fileext = ".pdf")
    grDevices::pdf(archivo, ancho, 6)
    on.exit(grDevices::dev.off())
    x <- .filas_leyenda(ggplot2::ggplot_build(g)$plot)
    if (length(x)) x[[1]]$params$nrow else 1
  }
  expect_identical(filas(16), 1)
  expect_gt(filas(5), 1)
})

test_that("en un panel pequeño se reduce todo el gráfico y en uno normal, nada", {
  usar_base_sintetica()
  cuerpo <- function(g, texto, ancho, alto) {
    x <- .en_archivo(g, ancho, alto)
    x$cuerpo[x$texto == texto][1]
  }
  g <- general_barras(2025)
  titulo <- "Índice de Competitividad Regional"
  expect_lt(cuerpo(g, titulo, 4, 4), cuerpo(g, titulo, 7, 5))
  expect_equal(cuerpo(g, titulo, 7, 5), cuerpo(g, titulo, 12, 9))
  # El gráfico original no cambia al dibujarlo.
  antes <- g$layers[[1]]$aes_params
  .en_archivo(g, 3.5, 3)
  expect_identical(g$layers[[1]]$aes_params, antes)
})

test_that("los argumentos propios de cada marca se conservan", {
  usar_base_sintetica()
  franja <- general_ponderacion(2025)$layers[[1]]
  expect_true("lineend" %in% franja$geom$parameters())
  expect_identical(franja$geom_params$lineend, "round")
  rotulo <- Filter(function(k) inherits(k$geom, "GeomTextRepel"),
                   general_largo(c(2024, 2025), regiones = c("Cusco", "Puno"))$layers)
  expect_true("seed" %in% rotulo[[1]]$geom$parameters())
})

test_that("un gráfico con muchos paneles avisa si falta alto", {
  usar_base_sintetica()
  g <- valor_dispersion(2025, "SAL")
  expect_message(.en_archivo(g, 7, 2.5), "Se lee mejor con un alto de")
  expect_no_message(.en_archivo(g, 7, 8))
  expect_no_message(.en_archivo(general_barras(2025), 4, 3))
})

test_that("los gráficos llevan un texto alternativo que se puede reemplazar", {
  usar_base_sintetica()
  datos <- general_tabla(2025)
  alto  <- datos$region[which.max(datos$puntaje_2025)]
  texto <- ggplot2::get_alt_text(general_barras(2025))
  expect_match(texto, "^Barras: .*INCORE 2025")
  expect_match(texto, paste0("Dato más alto: ", alto), fixed = TRUE)
  expect_match(ggplot2::get_alt_text(valor_mapa(2025, "SAL2")), "^Mapa: Anemia infantil")
  expect_match(ggplot2::get_alt_text(general_barras(2025) + ggplot2::labs(title = "Otro")),
               "^Barras: Otro")
  expect_equal(ggplot2::get_alt_text(general_barras(2025) + ggplot2::labs(alt = "Propio")),
               "Propio")
})

test_that("en un mapa pequeño, la escala de color deja libre el norte del país", {
  usar_base_sintetica()
  mapa <- general_mapa(2025)
  ancho <- function(medidas) {
    grDevices::pdf(NULL, width = medidas[1], height = medidas[2])
    on.exit(grDevices::dev.off())
    hecho <- ggplot2::ggplot_build(mapa)
    guia  <- hecho$plot$scales$get_scales("fill")$guide
    as.numeric(guia$params$theme$legend.key.width)
  }
  expect_equal(ancho(c(8, 7)), 120)
  expect_equal(ancho(c(5.5, 3.5)), 120 * 3.5 / 4.8)
})

test_that("las tablas con formato no llevan pesos numéricos en Typst", {
  skip_if_not_installed("gt")
  skip_if_not_installed("knitr")
  usar_base_sintetica()
  previo <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  withr::defer(knitr::opts_knit$set(rmarkdown.pandoc.to = previo))
  withr::local_options(knitr.in.progress = TRUE)
  pesos <- function(formato) {
    knitr::opts_knit$set(rmarkdown.pandoc.to = formato)
    estilos <- general_tabla(2025, gt = TRUE)[["_styles"]]$styles
    unlist(lapply(estilos, function(x) x$cell_text$weight))
  }
  expect_true(is.numeric(pesos("html")))
  expect_setequal(pesos("typst"), c("bold", "normal"))
})
