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

test_that("un pilar en el lugar de la edición indica cómo escribirlo", {
  usar_base_sintetica()
  expect_error(general_barras("SAL"), "Se puede omitir si los demás argumentos llevan su nombre")
  expect_error(general_cambio("SAL"), "`desde` debe ser un año, por ejemplo 2025\\.$")
})

test_that("una selección vacía no equivale a todas las regiones", {
  usar_base_sintetica()
  expect_error(general_barras(2025, regiones = character(0)), "está vacía")
})

test_that("los mensajes explican usar_codigos y concuerdan en número", {
  usar_base_sintetica()
  expect_error(indc_barras(2025, indicador = "SAL2", usar_codigos = FALSE),
               "SAL2 es un código")
  expect_error(general_barras(2025, "SAL", usar_codigos = FALSE),
               "SAL es un código")
  expect_error(indc_largo(2020:2025, "LAB", c("SAL1", "SAL2")),
               "Los indicadores SAL1 y SAL2 no pertenecen")
  expect_warning(general_distribucion(2025, regiones = "Cusco", tipo = "violin"),
                 "1 región\\.")
})

test_that("GEN equivale a omitir el pilar en las brechas", {
  usar_base_sintetica()
  expect_equal(brecha_regiones(2020:2025, "GEN"), brecha_regiones(2020:2025))
})
