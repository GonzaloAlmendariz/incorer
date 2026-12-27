test_that("con pesos iguales se obtiene el puntaje publicado", {
  usar_base_sintetica()
  x <- ponderar_pilares(2025, c(EDU = 1))
  expect_equal(x$puntaje, x$puntaje_publicado)
  expect_equal(x$puesto, x$puesto_publicado)
  expect_true(all(x$cambio == 0))
  # Solo importa la proporción entre los pesos.
  dobles <- stats::setNames(rep(2, 6), catalogo_pilar()$codigo[-1])
  expect_equal(ponderar_pilares(2025, dobles)$puntaje, x$puntaje)
})

test_that("un solo pilar con peso reproduce su puntaje", {
  usar_base_sintetica()
  pesos <- stats::setNames(rep(0, 6), catalogo_pilar()$codigo[-1])
  pesos["SAL"] <- 3
  x <- ponderar_pilares(2025, pesos)
  salud <- .datos("puntaje", 2025, "SAL", "GEN")
  expect_equal(x$puntaje, salud$valor[match(x$region, salud$region)])
  expect_identical(x$puesto[1], 1L)
  expect_equal(x$cambio, x$puesto_publicado - x$puesto)
})

test_that("los pesos se validan", {
  usar_base_sintetica()
  expect_error(ponderar_pilares(2025, c(1, 2)), "nombres")
  expect_error(ponderar_pilares(2025, c(EDU = -1)), "negativos")
  expect_error(ponderar_pilares(2025, c(EDU = 1, `Educación` = 2)), "repetido")
  expect_error(ponderar_pilares(2025, c(XYZ = 1)), "pilar")
  ceros <- stats::setNames(rep(0, 6), catalogo_pilar()$codigo[-1])
  expect_error(ponderar_pilares(2025, ceros), "mayor que 0")
})

test_that("el rango contiene el puesto publicado y crece con la variación", {
  usar_base_sintetica()
  x <- rango_puestos(2025)
  expect_equal(nrow(x), 25)
  expect_true(all(x$puesto_mejor <= x$puesto & x$puesto <= x$puesto_menor))
  expect_true(all(x$conserva > 0 & x$conserva <= 1))
  fijas <- x$puesto_mejor == x$puesto_menor
  expect_true(all(x$conserva[fijas] == 1))
  y <- rango_puestos(2025, 0.1)
  expect_true(all(y$puesto_mejor >= x$puesto_mejor))
  expect_true(all(y$puesto_menor <= x$puesto_menor))
  # Un caso con pesos dentro del rango no sale de él.
  z <- ponderar_pilares(2025, c(EDU = 1.5, SAL = 0.5))
  z <- z[match(x$region, z$region), ]
  expect_true(all(z$puesto >= x$puesto_mejor & z$puesto <= x$puesto_menor))
  expect_error(rango_puestos(2025, 1), "variacion")
  expect_error(rango_puestos(2025, "a"), "variacion")
})

test_that("el gráfico de los rangos se dibuja", {
  usar_base_sintetica()
  expect_dibuja(general_ponderacion(2025))
  expect_dibuja(general_ponderacion(2024, 0.25, resaltar = c("Cusco", "Puno")))
  expect_match(.texto_rango("Cusco", 2025), "Cusco")
})

test_that("la unidad de cada panel queda fuera del área de los datos", {
  usar_base_sintetica()
  p <- valor_dispersion(2025, "SAL")
  capa <- p$layers[[length(p$layers)]]
  expect_true(all(startsWith(as.character(capa$data$unidad_txt),
                             "Porcentaje")))
  expect_dibuja(valor_dispersion(2025, "SAL", resaltar = "Cusco"))
})

test_that("la nota de la fuente omite la mención a los cálculos del IPE", {
  df <- data.frame(fuente = c("DIGEMID. Cáculos IPE.", "INEI. Cálculos IPE."),
                   anio = 2024, valor = 1, edicion = 2025)
  usar_base_sintetica()
  nota <- .nota_fuente(df)
  expect_no_match(nota, "culos IPE")
  expect_match(nota, "DIGEMID; INEI")
})
