test_that("informe_edicion() genera la página con todas las secciones", {
  skip_if_not_installed("patchwork")
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available("2.0"))
  usar_base_sintetica()
  archivo <- withr::local_tempfile(fileext = ".html")
  suppressWarnings(informe_edicion(2025, archivo, abrir = FALSE))
  texto <- paste(readLines(archivo, warn = FALSE), collapse = " ")
  for (titulo in c("Puntaje general", "Puntaje por pilar", "Cambio desde la edición 2024",
                   "Brecha entre regiones", "Puesto según el peso de los pilares")) {
    expect_match(texto, titulo, fixed = TRUE)
  }
  expect_match(texto, "cálculo propio, no del IPE", fixed = TRUE)
  expect_error(informe_edicion(2025, "x.pdf"), "html o .docx")
})

test_that("los textos de la edición coinciden con los datos", {
  usar_base_sintetica()
  df <- .puestos_edicion(2025)
  expect_equal(nrow(df), 25)
  expect_equal(df$cambio, df$valor - df$valor_previo)
  expect_match(.texto_edicion(2025), df$region[1], fixed = TRUE)
  expect_match(.texto_cambio_edicion(2025), df$region[which.max(df$cambio)],
               fixed = TRUE)
  extremos <- .extremos_pilares(2025)
  expect_equal(nrow(extremos), 6)
})

test_that("la primera edición no se compara con otra", {
  usar_base_sintetica()
  expect_null(.edicion_previa(2020))
  expect_equal(nrow(.cifras_edicion(2020)), 3)
  expect_no_match(.texto_edicion(2020), "Desde")
  expect_false(any(grepl("Puesto [0-9]", names(.tabla_puestos(2020)))))
})

test_that("una edición anterior avisa que su informe impreso puede diferir", {
  usar_base_sintetica()
  expect_equal(incorer:::.texto_ediciones(2025), "")
  expect_match(incorer:::.texto_ediciones(2021), "base de 2025.*informe que publicó en 2021")
  # La fuente de un gráfico es la base, no el informe de esa edición.
  expect_match(general_aportes(2020, 2021, "Puno")$labels$caption, "INCORE 2025")
  expect_match(general_diferencia(2021, "Puno", "Cusco")$labels$caption, "INCORE 2025")
})

test_that("un informe se genera desde otro documento", {
  skip_if_not_installed("patchwork")
  skip_if_not_installed("rmarkdown")
  skip_if_not_installed("xfun")
  skip_if_not(rmarkdown::pandoc_available("2.0"))
  skip_if(exists(".__DEVTOOLS__", envir = asNamespace("incorer")),
          "la sesión nueva necesita el paquete instalado")
  usar_base_sintetica()
  carpeta   <- withr::local_tempdir()
  documento <- file.path(carpeta, "documento.Rmd")
  writeLines(c("```{r}",
               "for (region in c('Cusco', 'Puno')) {",
               "  incorer::informe_region(region, 2025, abrir = FALSE)",
               "}",
               "fin <- incorer::general_tabla(2025)",
               "```"), documento)
  rmarkdown::render(documento, output_format = "html_document", quiet = TRUE,
                    envir = new.env())
  expect_true(all(file.exists(file.path(carpeta, c("documento.html",
                                                   "incore-2025-cusco.html",
                                                   "incore-2025-puno.html")))))
})
