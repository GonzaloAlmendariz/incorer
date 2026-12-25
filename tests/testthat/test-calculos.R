test_that("los gráficos de valores no mezclan el valor con el puntaje", {
  usar_base_sintetica()
  esperado <- leer_total(edicion = 2025, indicador = "EDU2",
                         region = "Moquegua", unidad = "Porcentaje de prueba",
                         verbose = FALSE)$valor
  for (grafico in list(valor_dispersion(2025, "EDU"),
                       valor_distribucion(2025, "EDU"),
                       valor_barras(2025, indicador = "EDU2"))) {
    df <- grafico$data
    df <- df[df$region == "Moquegua", ]
    if ("ind_cod" %in% names(df)) df <- df[df$ind_cod == "EDU2", ]
    expect_equal(df$valor, esperado)
  }
})

test_that("bivalor_correlaciones usa los valores y acepta grupos", {
  skip_if_not_installed("GGally")
  usar_base_sintetica()
  grafico <- bivalor_correlaciones(2025, c("EDU2", "SAL2"), regiones = "gr_sur")
  expect_equal(nrow(grafico$data), 8)
  expect_gt(max(grafico$data), 10)
})

test_that("el promedio corresponde a las regiones elegidas o a las 25", {
  usar_base_sintetica()
  puntajes <- general_tabla(2025)
  sur <- puntajes$puntaje_2025[
    puntajes$region %in% incorer_get_region_groups()$gr_sur
  ]
  con <- function(x) formatC(mean(x), digits = 2, format = "f")

  grafico <- general_media(2025, regiones = "gr_sur")
  expect_match(grafico$labels$subtitle, con(sur), fixed = TRUE)
  expect_no_match(grafico$labels$subtitle, "nacional")

  grafico <- general_media(2025, regiones = "gr_sur", promedio_nacional = TRUE)
  expect_match(grafico$labels$subtitle, con(puntajes$puntaje_2025),
               fixed = TRUE)
})

test_that("Perú aparece solo cuando se pide", {
  usar_base_sintetica()
  expect_false("Perú" %in% general_tabla(2025)$region)
  expect_false("Perú" %in% ind_tabla(2025, modo = "pilares")$region)
  expect_false("Perú" %in% indc_tabla(2025, "EDU")$region)
  expect_true("Perú" %in% general_tabla(2025, incluir_peru = TRUE)$region)
  expect_true(
    "Perú" %in% ind_tabla(2025, modo = "pilares", incluir_peru = TRUE)$region
  )
  expect_true("Perú" %in% bivalor_dispersion(
    2025, "EDU2", "SAL2", incluir_peru = TRUE
  )$data$region)
  expect_false("Perú" %in% general_radar(2025)$data$region)
})

test_that("las tablas de puntajes y valores tienen la misma forma", {
  usar_base_sintetica()
  puntajes <- indc_tabla(2024:2025, "EDU", indicadores = c("EDU1", "EDU2"))
  valores <- valor_tabla(2024:2025, "EDU", indicadores = c("EDU1", "EDU2"))
  expect_named(puntajes, names(valores))
  expect_equal(puntajes$EDU2_2025 * 100, valores$EDU2_2025)
  largo <- indc_tabla(2025, "EDU", largo = TRUE)
  expect_equal(nrow(largo), 25 * 7)
})

test_that("bivalor_largo pide dos indicadores distintos", {
  usar_base_sintetica()
  expect_error(bivalor_largo(2020:2025, "EDU2", "EDU2"), "mismo indicador")
})
