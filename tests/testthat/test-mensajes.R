test_that("un indicador se puede escribir en segundo lugar", {
  usar_base_sintetica()
  uno <- indc_barras(2025, "SAL2")
  otro <- indc_barras(2025, indicador = "SAL2")
  expect_identical(uno$data, otro$data)
  expect_identical(uno$labels$title, otro$labels$title)
  expect_error(indc_barras(2025, "SAL"), "Falta `indicador`")
  expect_error(indc_barras(2025, "SAL", "EDU2"), "no pertenece")
})

test_that("los errores orientan a la opción correcta", {
  usar_base_sintetica()
  expect_error(general_barras(2025, regiones = "Callao"), "Lima\\*")
  expect_error(general_barras(2025, regiones = "Lima"), "Lima Provincias")
  expect_error(general_barras(2025, regiones = "sur"), "gr_sur")
  expect_error(general_barras(2025, regiones = "cuzco"), "Cusco")
  expect_error(indc_barras(2025, "anemia"),
               "Opciones parecidas: Anemia infantil \\(SAL2\\)\\.$")
})
