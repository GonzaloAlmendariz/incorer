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

test_that("el pilar se deduce de los indicadores", {
  usar_base_sintetica()
  con <- indc_largo(2020:2025, "SAL", indicadores = c("SAL1", "SAL2"))
  sin <- indc_largo(2020:2025, indicadores = c("SAL1", "SAL2"))
  expect_equal(sin$data, con$data)
  expect_equal(sin$labels$title, con$labels$title)
  expect_error(indc_largo(2020:2025, indicadores = c("SAL1", "EDU1")),
               "pilares distintos: Salud, Educación")
  expect_error(indc_largo(2020:2025), "Falta `pilar`")
})

test_that("un argumento ausente se nombra con un ejemplo", {
  usar_base_sintetica()
  expect_error(indc_barras(2025), "Falta `indicador`, por ejemplo")
  expect_error(general_cambio(), "Falta `desde`, por ejemplo desde = 2025")
})

test_that("sin edición se usa la más reciente, y sin ediciones, todas", {
  usar_base_sintetica()
  todas <- sort(unique(leer_incore()$edicion))
  ultima <- max(todas)
  expect_equal(general_barras()$data, general_barras(ultima)$data)
  expect_equal(general_barras()$labels$subtitle, general_barras(ultima)$labels$subtitle)
  expect_equal(general_mapa()$labels$subtitle, general_mapa(ultima)$labels$subtitle)
  expect_equal(indc_barras(indicador = "SAL2")$data, indc_barras(ultima, "SAL2")$data)
  expect_equal(general_largo()$data, general_largo(todas)$data)
  expect_equal(general_puestos()$data, general_puestos(todas)$data)
  expect_equal(valor_largo(indicadores = "SAL2")$data,
               valor_largo(todas, indicadores = "SAL2")$data)
  expect_equal(brecha_regiones(), brecha_regiones(todas))
  expect_equal(general_cambio(ultima - 1)$data,
               general_cambio(ultima - 1, ultima)$data)
})

test_that("un cambio que se escribe como cero no es mejora ni retroceso", {
  df <- tibble::tibble(region = rep(c("Cusco", "Puno", "Ica"), each = 2),
                       edicion = rep(c(2024, 2025), 3),
                       valor = c(5, 5.001, 5, 6, 5, 4))
  p <- .g_cambio(df, c(2024, 2025), "a", "b", "c", "d", .puntaje)
  expect_equal(as.character(p$data$efecto), c("Sin cambio", "Mejora", "Retroceso"))
})

test_that("los ejes separan los miles y respetan los datos ausentes", {
  expect_equal(.marca_eje(c(0, 1000, NA)), c("0", "1,000", NA))
})

test_that("la nota nombra cada fuente una vez", {
  usar_base_sintetica()
  df <- data.frame(fuente = c("INEI. Cálculos IPE.", "INEI; SBS. Cálculos IPE.",
                              "Adex. INEI. Cálculos IPE"),
                   edicion = 2025, anio = NA, valor = 1)
  expect_match(.nota_fuente(df), "con datos de INEI; SBS; Adex\\.$")
})

test_that("una región conserva su color en la dispersión, la serie y el radar", {
  usar_base_sintetica()
  regiones <- c("Puno", "Cusco", "Tacna", "Ica", "Piura")
  colores <- function(p, escala) {
    p$scales$get_scales(escala)$palette(5)[regiones]
  }
  dispersion <- colores(general_dispersion_pilares(resaltar = regiones), "fill")
  expect_equal(colores(general_largo(regiones = regiones), "colour"), dispersion)
  expect_equal(colores(general_radar(regiones = regiones), "colour"), dispersion)
  expect_length(unique(dispersion), 5)
})

test_that("los puntos resaltados con casi el mismo dato se separan", {
  df <- data.frame(categoria = "a", valor = c(5, 5.1, 8, 5.05),
                   frente = c(TRUE, TRUE, TRUE, FALSE))
  expect_equal(.separar_puntos(df), c(-0.1, 0.1, 0, 0))
  expect_equal(.separar_puntos(transform(df, frente = FALSE)), rep(0, 4))
})
