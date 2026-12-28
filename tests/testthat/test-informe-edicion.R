test_that("informe_edicion() genera la página con todas las secciones", {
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
