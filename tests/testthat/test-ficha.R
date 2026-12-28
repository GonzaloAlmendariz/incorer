test_that("la ficha se dibuja para cualquier región y edición", {
  skip_if_not_installed("patchwork")
  usar_base_sintetica()
  expect_dibuja(ficha_region("Cusco", 2025))
  # La primera edición no tiene evolución.
  expect_dibuja(ficha_region("LOR", 2020))
})

test_that("el informe se genera en HTML", {
  skip_if_not_installed("patchwork")
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available("2.0"))
  usar_base_sintetica()
  archivo <- withr::local_tempfile(fileext = ".html")
  expect_equal(basename(informe_region("Cusco", 2025, archivo, abrir = FALSE)),
               basename(archivo))
  texto <- paste(readLines(archivo, warn = FALSE), collapse = "\n")
  expect_match(texto, "Regiones con un perfil similar", fixed = TRUE)
  expect_match(texto, "Brecha entre regiones", fixed = TRUE)
  for (i in c("Anemia infantil", "Comisarías en buen estado")) {
    expect_match(texto, i, fixed = TRUE)
  }
  expect_error(informe_region("Cusco", 2025, "x.pdf"), "html o .docx")
})

test_that("el informe se genera en Word con su plantilla", {
  skip_if_not_installed("patchwork")
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available("2.0"))
  usar_base_sintetica()
  archivo <- withr::local_tempfile(fileext = ".docx")
  letra <- getOption("incorer.letra")
  suppressWarnings(informe_region("LOR", 2020, archivo, abrir = FALSE))
  expect_gt(file.size(archivo), 20000)
  # El informe no cambia la letra de la sesión.
  expect_identical(getOption("incorer.letra"), letra)

  partes <- utils::unzip(archivo, list = TRUE)$Name
  expect_true(any(grepl("^word/footer", partes)))
  carpeta <- withr::local_tempdir()
  utils::unzip(archivo, "word/document.xml", exdir = carpeta)
  texto <- paste(readLines(file.path(carpeta, "word/document.xml"),
                           encoding = "UTF-8", warn = FALSE), collapse = "")
  expect_true(grepl("footerReference", texto))
  # Cada tabla termina con el párrafo que la separa de lo que sigue.
  veces <- function(x) lengths(regmatches(texto, gregexpr(x, texto, fixed = TRUE)))
  expect_equal(veces("w:val=\"Separador\""), veces("<w:tbl>"))
  expect_false(grepl(">NA<", texto))
  expect_false(grepl("docPr descr=\"\"", texto))
})

test_that("las tablas del informe protegen los signos de HTML", {
  tabla <- data.frame(Nombre = .html("A < B & C"), Puntaje = .html_regla("4.50", list(c(2, 4.5))))
  texto <- .html_tabla(tabla)
  expect_match(texto, "A &lt; B &amp; C", fixed = TRUE)
  expect_match(texto, "M45.0 0V16", fixed = TRUE)
  expect_equal(.html_regla("s. d.", list(NA_real_)), "s. d.")
})

test_that("el resumen nombra los puestos y el cambio desde la primera edición", {
  usar_base_sintetica()
  texto <- .texto_resumen("Cusco", 2025)
  expect_match(texto, "Su mejor puesto por pilar es el \\d+, en ")
  expect_match(texto, "Desde 2020, su puntaje general (subió|bajó|es el mismo)")
  # La primera edición no tiene con qué compararse.
  expect_match(texto, "cálculo propio")
  expect_no_match(.texto_resumen("Cusco", 2020), "Desde")
})

test_that("la primera edición muestra el lugar de la región entre las demás", {
  usar_base_sintetica()
  primera <- .datos_ficha("Cusco", 2020)
  p <- .g_ficha_general(primera)
  expect_equal(nrow(p$data), primera$total)
  expect_equal(p$data$region[p$data$propia], "Cusco")
  expect_match(.titulo_ficha_general(primera), "^Puntaje general de las")
  expect_equal(.titulo_ficha_general(.datos_ficha("Cusco", 2025)),
               "Evolución del puntaje general")
})

test_that("la ficha se reduce completa en un espacio pequeño", {
  skip_if_not_installed("patchwork")
  skip_if_not_installed("ragg")
  usar_base_sintetica()
  ficha <- ficha_region("Cusco", 2025)
  es_imagen <- function(ancho, alto) {
    grDevices::pdf(NULL, width = ancho, height = alto)
    on.exit(grDevices::dev.off())
    print(ficha)
    imagen <- grid::grid.get("GRID.rastergrob", grep = TRUE)
    inherits(imagen, "rastergrob")
  }
  expect_true(es_imagen(6, 4.5))
  expect_false(es_imagen(10, 8.6))
})
