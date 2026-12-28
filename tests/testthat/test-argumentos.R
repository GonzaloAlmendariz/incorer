# Los argumentos comunes funcionan igual en todas las familias.

test_that("resaltar está disponible en los gráficos con regiones", {
  usar_base_sintetica()
  graficos <- list(
    general_media(2025, resaltar = "Cusco"),
    indc_media(2025, "SAL2", resaltar = "Cusco"),
    valor_media(2025, "SAL2", resaltar = "Cusco"),
    general_mapa(2025, resaltar = c("Cusco", "Tumbes")),
    indc_mapa(2025, "SAL2", resaltar = "Cusco"),
    valor_mapa(2025, "SAL2", resaltar = "Cusco"),
    general_heatmap(2020:2025, resaltar = "Cusco"),
    indc_heatmap(2025, "SAL", resaltar = "Cusco"),
    general_distribucion(2025, resaltar = "Cusco"),
    indc_distribucion(2025, "SAL", resaltar = "Cusco"),
    valor_distribucion(2025, "SAL", resaltar = "Cusco"),
    general_cambio(2021, 2025, resaltar = "Cusco"),
    indc_cambio(2021, 2025, "SAL2", resaltar = "Cusco"),
    valor_cambio(2021, 2025, "SAL2", resaltar = "Cusco"),
    bivalor_dispersion(2025, "INF1", "SAL1", resaltar = "Cusco")
  )
  for (grafico in graficos) expect_dibuja(grafico)
  expect_error(general_media(2025, regiones = "gr_sur", resaltar = "Loreto"),
               "Ninguna región")
})

test_that("al resaltar, las demás regiones quedan atenuadas", {
  usar_base_sintetica()
  datos <- ggplot2::layer_data(general_media(2025, resaltar = "Cusco"), 3)
  expect_equal(sum(datos$alpha == 1), 1)
  datos <- ggplot2::layer_data(general_media(2025), 3)
  expect_true(all(datos$alpha == 1))
})

test_that("label_indicador reemplaza a los nombres anteriores", {
  usar_base_sintetica()
  titulo <- function(p) p$labels$title
  nuevo <- indc_media(2025, "SAL2", label_indicador = "codigo")
  expect_equal(titulo(nuevo), "SAL2")
  expect_equal(titulo(indc_media(2025, "SAL2", label_indicador = "cod")), "SAL2")
  expect_equal(titulo(indc_media(2025, "SAL2", subtitulo_nombre = FALSE)), "SAL2")
  expect_equal(titulo(indc_mapa(2025, "SAL2", subtitulo_nombre = FALSE)), "SAL2")
  expect_false(titulo(indc_media(2025, "SAL2")) == "SAL2")
  expect_dibuja(indc_radar(2025, "SAL", regiones = "gr_sur",
                           etiquetas_indicadores = "codigo"))
  expect_dibuja(indc_largo(2020:2025, "SAL", regiones = c("AQP", "CUS"),
                           facet_label_nombre = FALSE))
})

test_that("valor_media usa la unidad original", {
  usar_base_sintetica()
  puntaje <- ggplot2::layer_data(indc_media(2025, "SAL2"), 3)
  valor   <- ggplot2::layer_data(valor_media(2025, "SAL2"), 3)
  expect_equal(sort(valor$x), sort(puntaje$x) * 100)
  # El color depende del sentido: aquí un valor mayor es un mejor resultado.
  expect_equal(valor$colour[which.max(valor$x)], "#0B5E90")
})

test_that("los mapas de calor aceptan la edición primero", {
  usar_base_sintetica()
  datos <- function(p) ggplot2::layer_data(p, 1)[c("x", "y", "fill")]
  expect_equal(datos(indc_heatmap(2025, "SAL")),
               datos(indc_heatmap(pilar = "SAL", edicion = 2025)))
  expect_equal(datos(indc_heatmap(2020:2025, "SAL2")),
               datos(indc_heatmap("tiempo", indicador = "SAL2",
                                  ediciones = 2020:2025)))
  pilares <- ggplot2::layer_data(general_heatmap(2025, modo = "pilares"), 1)
  expect_equal(length(unique(pilares$x)), 6)
  expect_dibuja(general_heatmap(2020:2025, pilar = "SAL"))
})

test_that("general_tabla y valor_dispersion comparten las opciones de la familia", {
  usar_base_sintetica()
  tabla <- general_tabla(2025, pilar = "SAL", gt = FALSE)
  expect_s3_class(tabla, "data.frame")
  expect_equal(nrow(tabla), 25)
  expect_dibuja(valor_dispersion(2025, "SAL", mostrar_promedio = TRUE))
})

test_that("la leyenda oculta no aparece al resaltar una distribución", {
  usar_base_sintetica()
  withr::local_png(withr::local_tempfile(fileext = ".png"), width = 600,
                   height = 450, res = 75)
  hecho <- ggplot2::ggplot_build(indc_distribucion(2025, "SAL",
                                                   resaltar = "Cusco"))
  expect_false("fill" %in% names(hecho$plot$guides$params[[1]]$key))
})

test_that("mostrar_recta usa la regresión de las regiones, sin Perú", {
  usar_base_sintetica()
  p <- bivalor_dispersion(2025, "INF1", "SAL1", mostrar_recta = TRUE,
                          incluir_peru = TRUE)
  datos <- p$data[p$data$region != "Perú", ]
  recta <- ggplot2::layer_data(p, 1)
  esperada <- unname(stats::coef(stats::lm(y ~ x, datos)))
  expect_equal(c(recta$intercept, recta$slope), esperada)
  expect_match(p$labels$subtitle, sprintf("%.2f", stats::cor(datos$x, datos$y)),
               fixed = TRUE)
  expect_message(bivalor_dispersion(2025, "INF1", "SAL1", c("CUS", "PUN"),
                                    mostrar_recta = TRUE), "suficientes")
})

test_that("una tabla reúne indicadores de varios pilares", {
  usar_base_sintetica()
  tabla <- valor_tabla(2025, indicadores = c("SAL2", "EDU1"))
  expect_named(tabla, c("region", "SAL2_2025", "EDU1_2025"))
  expect_equal(tabla$EDU1_2025, valor_tabla(2025, "EDU")$EDU1_2025)
  expect_equal(nrow(indc_tabla(2025, indicadores = c("SAL2", "EDU1"), largo = TRUE)), 50L)
  expect_error(indc_tabla(2025, "SAL", c("SAL2", "EDU1")), "no pertenece")
  expect_error(indc_largo(2020:2025, indicadores = c("SAL2", "EDU1")), "un solo pilar")
  skip_if_not_installed("gt")
  expect_s3_class(valor_tabla(2025, indicadores = c("SAL2", "EDU1"), gt = TRUE), "gt_tbl")
})

test_that("general_tabla() tiene un formato largo", {
  usar_base_sintetica()
  larga <- general_tabla(2024:2025, pilar = "SAL", largo = TRUE)
  ancha <- general_tabla(2024:2025, pilar = "SAL")
  expect_named(larga, c("region", "edicion", "valor"))
  expect_equal(larga$valor[larga$edicion == 2025], ancha$puntaje_2025)
  expect_equal(ind_tabla(2024:2025, largo = TRUE), general_tabla(2024:2025, largo = TRUE))
})
