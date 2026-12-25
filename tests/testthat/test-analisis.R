test_that("buscar_indicador no distingue tildes ni mayúsculas", {
  expect_equal(buscar_indicador("DESNUTRICION")$codigo, "SAL1")
  expect_true(all(c("INF1", "EDU6") %in% buscar_indicador("agua")$codigo))
  expect_equal(buscar_indicador("agua clorada")$codigo, "INF4")
  expect_message(vacio <- buscar_indicador("xyz"), "Ningún")
  expect_equal(nrow(vacio), 0)
})

test_that("la escala se recupera a partir de la base", {
  usar_base_sintetica()
  escala <- escala_indicadores(2025)
  expect_equal(nrow(escala), 42)
  # En la base de prueba el valor es 100 veces el puntaje.
  expect_equal(escala$puntaje_0, rep(0, 42), tolerance = 1e-6)
  expect_equal(escala$puntaje_10, rep(1000, 42), tolerance = 1e-6)
})

test_that("la escala reconoce los indicadores en los que más es peor", {
  base <- base_sintetica()
  anemia <- grepl("^4.2", base$Indicador) & base$Unidad != "Puntaje del 0 al 10"
  base$Valor[anemia] <- 1000 - base$Valor[anemia]
  incore_base(base)
  withr::defer(incore_base("inicial"))
  escala <- escala_indicadores(2025)
  expect_equal(escala$codigo[escala$sentido == "Reduce el puntaje"], "SAL2")
  # Una reducción de la anemia es una mejora.
  cambio <- valor_cambio(2020, 2025, "SAL2")$data
  expect_true(all((cambio$cambio <= 0) == (cambio$efecto == "Mejora")))
})

test_that("verificar_base encuentra los puntajes que no coinciden", {
  usar_base_sintetica()
  expect_message(limpia <- verificar_base(), "coinciden")
  expect_equal(nrow(limpia), 0)

  base <- base_sintetica()
  fila <- base$Edición == 2023 & base$Región == "Cusco" &
    grepl("^5.2", base$Indicador) & base$Unidad == "Puntaje del 0 al 10"
  base$Valor[fila] <- base$Valor[fila] + 0.7
  incore_base(base)
  salida <- verificar_base()
  expect_setequal(salida$codigo, c("EDU2", "EDU"))
  expect_equal(unique(salida$region), "Cusco")
  expect_equal(nrow(verificar_base(2024)), 0)
})

test_that("simular_puntaje reparte el cambio entre pilar e índice", {
  usar_base_sintetica()
  escala <- 100
  antes <- simular_puntaje(2025, "Puno", c(EDU2 = 100))
  actual <- antes$puntaje_actual[antes$codigo == "EDU2"]
  salida <- simular_puntaje(2025, "Puno", c(EDU2 = (actual + 0.42) * escala))
  salida$diferencia <- salida$puntaje_simulado - salida$puntaje_actual
  expect_equal(salida$codigo, c("EDU2", "EDU", "GEN"))
  expect_equal(salida$diferencia, c(0.42, 0.42 / 7, 0.42 / 42))

  # El puntaje no pasa de 10 y una región con 10 ocupa el primer puesto.
  tope <- simular_puntaje(2025, "PUN", c(EDU2 = 5000))
  expect_equal(tope$puntaje_simulado[1], 10)
  expect_equal(tope$puesto_simulado[1], 1L)
})

test_that("simular_puntaje sin cambios devuelve el puntaje publicado", {
  usar_base_sintetica()
  valor <- valor_tabla(2025, "EDU", "EDU2")
  valor <- valor$EDU2_2025[valor$region == "Puno"]
  salida <- simular_puntaje(2025, "Puno", c(EDU2 = valor))
  expect_equal(salida$puntaje_actual, salida$puntaje_simulado)
  expect_equal(salida$puesto_actual, salida$puesto_simulado)
})

test_that("simular_puntaje explica los argumentos incorrectos", {
  usar_base_sintetica()
  expect_error(simular_puntaje(2025, "Puno", c(30)), "con nombres")
  expect_error(simular_puntaje(2025, "gr_sur", c(EDU2 = 30)), "una sola")
  expect_error(simular_puntaje(2025, "Puno", c(XYZ = 30)), "No se reconoce")
})

test_that("regiones_similares empieza por la región elegida", {
  usar_base_sintetica()
  salida <- regiones_similares("CUS", 2025, n = 3)
  expect_equal(nrow(salida), 4)
  expect_equal(salida$region[1], "Cusco")
  expect_equal(salida$distancia[1], 0)
  expect_false(is.unsorted(salida$distancia))
})

test_that("los cambios entre ediciones se calculan y se dibujan", {
  usar_base_sintetica()
  tabla <- general_tabla(c(2021, 2025))
  datos <- general_cambio(2021, 2025)$data
  esperado <- tabla$puntaje_2025 - tabla$puntaje_2021
  expect_equal(datos$cambio[match(tabla$region, datos$region)], esperado,
               tolerance = 0.02)
  expect_error(general_cambio(2025, 2021), "anterior")
  expect_dibuja(general_cambio(2021, 2025, "SAL", "gr_sur"))
  expect_dibuja(indc_cambio(2021, 2025, "EDU2"))
  expect_dibuja(valor_cambio(2021, 2025, "EDU2"))
  expect_dibuja(general_puestos(2020:2025))
  expect_dibuja(general_puestos(2020:2025, "EDU", resaltar = "gr_selva"))
})
