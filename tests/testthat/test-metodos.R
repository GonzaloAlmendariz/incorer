test_that("comparar_metodos() parte del puesto publicado", {
  usar_base_sintetica()
  x <- comparar_metodos(2025)
  r <- rango_puestos(2025)
  expect_equal(x$puesto[match(r$region, x$region)], r$puesto)
  expect_equal(nrow(x), 25)
  metodos <- as.matrix(x[2:8])
  expect_equal(x$puesto_mejor, unname(apply(metodos, 1, min)))
  expect_equal(x$puesto_menor, unname(apply(metodos, 1, max)))
  expect_true(all(metodos >= 1 & metodos <= 25))
})

test_that("la media geométrica castiga un pilar muy bajo", {
  # Dos regiones con el mismo promedio y distinto equilibrio.
  base <- base_sintetica(2025)
  puntaje <- base$Unidad == "Puntaje del 0 al 10" & base$Región != "Perú"
  fijar <- function(region, pilar, valor) {
    i <- puntaje & base$Región == region & base$Pilar == pilar
    base$Valor[i] <<- valor
  }
  pilares <- catalogo_pilar()$nombre[-1]
  for (p in pilares) fijar("Cusco", p, 5)
  for (k in seq_along(pilares)) fijar("Puno", pilares[k], if (k == 1) 1 else 5.9)
  incore_base(base)
  withr::defer(incore_base("inicial"))
  m <- .por_pilar(.matriz_puntajes(2025))
  expect_gt(mean(m["Puno", ]), mean(m["Cusco", ]))
  expect_lt(prod(m["Puno", ]), prod(m["Cusco", ]))
})

test_that("el alfa de Cronbach coincide con casos conocidos", {
  a <- c(1, 2, 3, 4, 5)
  expect_equal(.alfa(cbind(a, a)), 1)
  # Var(1, 2) = 2.5 y 2.5, y la suma es constante salvo el último caso.
  b <- c(2, 1, 4, 3, 5)
  esperado <- 2 * (1 - (var(a) + var(b)) / var(a + b))
  expect_equal(.alfa(cbind(a, b)), esperado)
  expect_true(is.na(.alfa(cbind(a, 6 - a))))
})

test_that("consistencia_pilares() devuelve una fila por indicador", {
  usar_base_sintetica()
  x <- consistencia_pilares(2025)
  expect_equal(nrow(x), 42)
  expect_true(all(abs(x$con_su_pilar) <= 1 + 1e-9))
  expect_false(is.unsorted(-x$alfa))
})

test_that("con la base real, el puesto publicado se conserva y el gráfico se dibuja", {
  skip_if(!nzchar(Sys.getenv("INCORE_BASE")))
  incore_base(Sys.getenv("INCORE_BASE"))
  withr::defer(incore_base("inicial"))
  for (e in c(2016, 2020, 2025)) {
    x <- comparar_metodos(e)
    r <- rango_puestos(e)
    expect_equal(x$puesto[match(r$region, x$region)], r$puesto)
  }
  expect_dibuja(general_metodos(2025, resaltar = "Puno"))
  expect_equal(unique(consistencia_pilares(2025)$pilar)[6], "Instituciones")
})
