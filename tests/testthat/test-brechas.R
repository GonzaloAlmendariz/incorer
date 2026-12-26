test_that("la brecha es la diferencia entre los dos grupos", {
  usar_base_sintetica()
  x <- brecha_regiones(c(2024, 2025))
  expect_setequal(x$codigo, catalogo_pilar()$codigo)
  expect_equal(x$brecha, x$superior - x$inferior)
  expect_true(all(x$brecha >= 0))
  # Con menos regiones por grupo, la brecha no puede ser menor.
  y <- brecha_regiones(c(2024, 2025), n = 1)
  expect_true(all(y$brecha >= x$brecha))
})

test_that("la brecha de un pilar se separa por indicador", {
  usar_base_sintetica()
  x <- brecha_regiones(c(2024, 2025), pilar = "SAL")
  expect_true(all(startsWith(x$codigo, "SAL")))
  df <- .puntajes_comparables(c(2024, 2025))
  uno <- df$puntaje[df$ind_cod == x$codigo[1] & df$edicion == x$edicion[1]]
  uno <- sort(uno)
  expect_equal(x$brecha[1], mean(utils::tail(uno, 5)) - mean(uno[1:5]))
})

test_that("solo se usan indicadores con dato en todas las ediciones", {
  usar_base_sintetica()
  df <- .puntajes_comparables(.ediciones_base())
  por_edicion <- tapply(df$ind_cod, df$edicion, function(x) sort(unique(x)))
  expect_length(unique(unname(por_edicion)), 1)
})

test_that("una región se compara con los dos grupos", {
  usar_base_sintetica()
  x <- brecha_regiones(c(2024, 2025), region = "Cusco")
  expect_equal(x$distancia, x$superior - x$puntaje)
  expect_equal(x[1:7], brecha_regiones(c(2024, 2025)))
  df <- .puntajes_comparables(c(2024, 2025))
  y <- brecha_regiones(c(2024, 2025), pilar = "SAL", region = "Cusco")
  expect_equal(y$puntaje[1], df$puntaje[df$region == "Cusco" &
                                          df$ind_cod == y$codigo[1] &
                                          df$edicion == y$edicion[1]])
  expect_dibuja(general_brechas(c(2024, 2025), region = "Cusco"))
  expect_error(brecha_regiones(c(2024, 2025), region = "Bogotá"))
})

test_that("el informe describe la brecha según el grupo de la región", {
  usar_base_sintetica()
  e <- .ediciones_base()
  regiones <- setdiff(catalogo_region()$nombre, "Perú")
  textos <- vapply(regiones, .texto_brecha, "", ediciones = e)
  expect_equal(sum(grepl("está entre las cinco", textos)), 5)
  expect_false(any(grepl("NA|-[0-9]", textos)))
  expect_dibuja(.g_brecha_informe("Cusco", e, columnas = 2))
})

test_that("los argumentos de la brecha se validan", {
  usar_base_sintetica()
  expect_error(brecha_regiones(2025), "ediciones")
  expect_error(brecha_regiones(c(2024, 2025), n = 0), "`n`")
  expect_error(brecha_regiones(c(2024, 2025), n = 2.5), "`n`")
  expect_error(brecha_regiones(c(2024, 2025), pilar = "XYZ"), "pilar")
})

test_that("el gráfico de las brechas se dibuja", {
  usar_base_sintetica()
  expect_dibuja(general_brechas(c(2024, 2025)))
  expect_dibuja(general_brechas(c(2024, 2025), pilar = "SAL", n = 1))
})

test_that("cada rótulo del mapa va dentro de su región o a la izquierda", {
  usar_base_sintetica()
  p <- general_mapa(2025)
  textos <- Filter(function(capa) "region" %in% names(capa$data) &&
                     "texto" %in% names(capa$data) &&
                     inherits(capa$geom, "GeomText"), p$layers)
  regiones <- unlist(lapply(textos, function(capa) capa$data$region))
  expect_length(regiones, 25)
  expect_false(anyDuplicated(regiones) > 0)
  fuera <- textos[[2]]$data
  # Los rótulos de la izquierda no se superponen.
  expect_true(all(-diff(fuera$y_rotulo) > 0.035 * diff(range(sf::st_bbox(peru_mapa)[c("ymin", "ymax")]))))
  expect_equal(.separar(c(3, 2.9, 1), 0.5), c(3.2, 2.7, 1))
})
