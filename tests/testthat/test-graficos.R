test_that("los gráficos del índice general se dibujan", {
  usar_base_sintetica()
  expect_dibuja(general_barras(2025))
  expect_dibuja(general_barras(2025, "SAL", "gr_sur", resaltar = "Cusco"))
  expect_dibuja(general_barras(2025, incluir_peru = TRUE, paleta = "viridis",
                               mostrar_leyenda = TRUE))
  expect_dibuja(general_dispersion_pilares(2025, resaltar = c("AQP", "LOR")))
  expect_dibuja(general_distribucion(2025, tipo = "violin", jitter = TRUE))
  expect_dibuja(general_distribucion(2025, modo = "general"))
  expect_dibuja(general_heatmap(2020:2025, anotar = TRUE,
                                ordenar = "por_ultimo"))
  expect_dibuja(general_largo(2020:2025))
  expect_dibuja(general_largo(2020:2025, "gr_selva", modo = "pilares"))
  expect_dibuja(general_radar(2025, etiquetas_pilares = "largo"))
  for (esquema in c("binario", "divergente", "semaforo", "region",
                    "monocromo")) {
    expect_dibuja(general_media(2025, esquema = esquema))
  }
})

test_that("los gráficos de un indicador se dibujan", {
  usar_base_sintetica()
  expect_dibuja(indc_barras(2025, indicador = "EDU2"))
  expect_dibuja(indc_dispersion(2025, "EDU"))
  expect_dibuja(indc_distribucion(2025, "EDU"))
  expect_dibuja(indc_heatmap(pilar = "EDU", edicion = 2025))
  expect_dibuja(indc_heatmap("tiempo", indicador = "EDU2",
                             ediciones = 2020:2025))
  expect_dibuja(indc_largo(2020:2025, "EDU", regiones = "gr_sur"))
  expect_dibuja(indc_largo(2020:2025, "EDU", c("EDU1", "EDU2"), "AQP",
                           facetear = FALSE))
  expect_dibuja(indc_media(2025, "EDU2", promedio_nacional = TRUE))
  expect_dibuja(indc_radar(2025, "EDU", regiones = c("AQP", "CUS")))
  expect_dibuja(valor_barras(2025, indicador = "EDU2", resaltar = "PUN"))
  expect_dibuja(valor_dispersion(2025, "EDU"))
  expect_dibuja(valor_distribucion(2025, "EDU"))
  expect_dibuja(valor_largo(2020:2025, "EDU", regiones = c("AQP", "CUS")))
})

test_that("los gráficos que usan paquetes opcionales se dibujan", {
  usar_base_sintetica()
  skip_if_not_installed("ggridges")
  expect_dibuja(valor_ridgeline("EDU2", 2020:2025))
  skip_if_not_installed("GGally")
  expect_dibuja(bivalor_correlaciones(2025, c("EDU2", "SAL2", "INF1")))
})

test_that("los gráficos de dos indicadores se dibujan", {
  usar_base_sintetica()
  expect_dibuja(bivalor_dispersion(2025, "EDU2", "SAL2"))
  expect_dibuja(bivalor_dispersion(2025, "EDU2", "SAL2",
                                   highlight_regiones = "gr_selva"))
  expect_dibuja(bivalor_largo(2020:2025, "EDU2", "SAL2", regiones = "AQP"))
})

test_that("los mapas usan el mapa incluido y no descargan nada", {
  usar_base_sintetica()
  local_mocked_bindings(
    mapa_peru = function(...) stop("No se debe descargar el mapa.")
  )
  expect_dibuja(general_mapa(2025))
  expect_dibuja(general_mapa(2025, regiones = "gr_sur", zoom = TRUE,
                             etiquetas = "region", pilar = "SAL"))
  expect_dibuja(indc_mapa(2025, "EDU2", etiquetas = "texto"))
  expect_dibuja(valor_mapa(2025, "EDU2", paleta = "viridis"))
})

test_that("las tablas con formato se generan", {
  skip_if_not_installed("gt")
  usar_base_sintetica()
  expect_s3_class(general_tabla(2024:2025, gt = TRUE), "gt_tbl")
  expect_s3_class(ind_tabla(2025, modo = "pilares", gt = TRUE), "gt_tbl")
  expect_s3_class(indc_tabla(2024:2025, "EDU", gt = TRUE), "gt_tbl")
  expect_s3_class(valor_tabla(2025, "EDU", gt = TRUE), "gt_tbl")
})

test_that("las letras del paquete se activan y se retiran", {
  skip_if_not_installed("ragg")
  skip_if_not_installed("systemfonts")
  usar_base_sintetica()
  withr::defer(letras_incore(FALSE))
  expect_true(letras_incore())
  # Una segunda llamada en la misma sesión no falla.
  expect_true(letras_incore())
  archivo <- withr::local_tempfile(fileext = ".png")
  ragg::agg_png(archivo, 800, 600)
  expect_no_warning(print(general_barras(2025)))
  grDevices::dev.off()
  expect_false(letras_incore(FALSE))
  expect_null(getOption("incorer.letra"))
})

test_that("el tramo del eje contiene todos los puntajes", {
  expect_equal(.limites_puntaje(c(3.4, 7.2)), c(3, 8))
  expect_equal(.limites_puntaje(c(0.1, 9.9), aire = 0.5), c(0, 10))
  usar_base_sintetica()
  for (p in list(general_media(2025), general_cambio(2020, 2025),
                 general_largo(2020:2025))) {
    expect_no_warning(ggplot2::ggplot_build(p))
  }
})
