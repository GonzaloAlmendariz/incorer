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
  for (i in c("Anemia infantil", "Comisarías en buen estado")) {
    expect_match(texto, i, fixed = TRUE)
  }
  expect_error(informe_region("Cusco", 2025, "x.pdf"), "html o .docx")
})
