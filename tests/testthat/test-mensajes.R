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
  expect_error(general_cambio("SAL"), "por ejemplo 2024\\. Los demás argumentos llevan su nombre, como pilar = \"SAL\"")
})

test_that("los pesos en el lugar de la edición indican cómo escribirlos", {
  usar_base_sintetica()
  expect_error(ponderar_pilares(c(SAL = 2)), "como pesos = c\\(\"SAL\" = 2\\)")
})

test_that("una región en el lugar de la edición indica cómo escribirla", {
  usar_base_sintetica()
  expect_error(simular_puntaje("Puno"), "como region = \"Puno\"")
  expect_error(general_barras("Cusco"), "como regiones = \"Cusco\"")
  expect_error(cambio_region(2024, "Puno"), "`hasta` debe ser un año.*region = \"Puno\"")
})

test_that("un argumento que falta se nombra en español", {
  skip_if_not_installed("patchwork")
  usar_base_sintetica()
  expect_error(ficha_region(), "`region` debe ser una sola región")
  expect_error(diferencia_regiones(2025, "Puno"), "`otra` debe ser una sola región")
  expect_error(simular_puntaje(2025, "Puno"), "`cambios` debe ser")
  expect_error(ponderar_pilares(2025), "`pesos` debe ser")
  archivo <- withr::local_tempfile(lines = "a,b", fileext = ".xlsx")
  expect_error(incore_base(archivo), "No se pudo leer")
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

test_that("un indicador sin dato en la edición indica en cuáles lo tiene", {
  base <- base_sintetica()
  base$Valor[base$Edición < 2023 & grepl("^4\\.2", base$Indicador)] <- NA
  incore_base(base)
  withr::defer(incore_base("inicial"))
  expect_error(indc_barras(2020, "SAL2"), "Tiene dato en 2023 a 2025\\.$")
})

test_that("una tabla del paquete sirve como selección de regiones", {
  usar_base_sintetica()
  mayores <- head(dplyr::arrange(general_tabla(2025), dplyr::desc(.data$puntaje_2025)), 3)
  expect_setequal(general_tabla(2025, regiones = mayores)$region, mayores$region)
  expect_setequal(general_tabla(2025, regiones = mayores["region"])$region, mayores$region)
  expect_error(general_tabla(2025, regiones = c("Puno", NA)), "valor vacío")
  expect_error(general_mapa(2025, paleta = "rojo"), "`paleta` debe ser una de estas")
})

test_that("un indicador en el lugar del pilar indica cómo pasarlo", {
  usar_base_sintetica()
  expect_error(valor_largo(2020:2025, "SAL2"), "indicadores = \"SAL2\"")
  expect_error(general_barras(2025, "Puno"), "regiones = \"Puno\"")
  # escala_indicadores() no tiene otros argumentos que sugerir.
  expect_error(escala_indicadores("SAL"), "por ejemplo 2025\\.$")
})

test_that("traducir_codigo() busca en todos los catálogos si no se indica uno", {
  expect_equal(traducir_codigo(c("AQP", "SAL", "SAL2")), c("Arequipa", "Salud", "Anemia infantil"))
})
