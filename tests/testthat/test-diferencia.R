# Puntaje general sin redondear.
general_de <- function(edicion, region) {
  df <- .datos("puntaje", edicion, "GEN", "GEN")
  df$valor[df$region == region]
}

test_that("los aportes suman la diferencia del puntaje general", {
  usar_base_sintetica()
  x <- diferencia_regiones(2025, "Cusco", "PUN")
  publicado <- general_de(2025, "Cusco") - general_de(2025, "Puno")
  expect_equal(x$aporte[x$nivel == "General"], publicado, tolerance = 1e-8)
  expect_equal(sum(x$aporte[x$nivel == "Pilar"]), publicado, tolerance = 1e-8)
  # Los indicadores de cada pilar suman el aporte del pilar.
  ind <- x[x$nivel == "Indicador", ]
  suma <- tapply(ind$aporte, substr(ind$codigo, 1, 3), sum)
  pilar <- x[x$nivel == "Pilar", ]
  expect_equal(as.numeric(suma[pilar$codigo]), pilar$aporte, tolerance = 1e-8)
})

test_that("invertir las regiones cambia el signo de los aportes", {
  usar_base_sintetica()
  a <- diferencia_regiones(2025, "Cusco", "Puno")
  b <- diferencia_regiones(2025, "Puno", "Cusco")
  expect_equal(a$aporte, -b$aporte)
  expect_error(diferencia_regiones(2025, "Cusco", "CUS"), "distintas")
})

test_that("con la base real, la diferencia es la publicada en todas las ediciones", {
  skip_if(!nzchar(Sys.getenv("INCORE_BASE")))
  incore_base(Sys.getenv("INCORE_BASE"))
  withr::defer(incore_base("inicial"))
  for (e in 2016:2025) {
    x <- diferencia_regiones(e, "Moquegua", "Puno")
    expect_equal(x$aporte[1], general_de(e, "Moquegua") - general_de(e, "Puno"),
                 tolerance = 1e-6)
  }
})

test_that("general_diferencia() dibuja pilares e indicadores", {
  usar_base_sintetica()
  expect_dibuja(general_diferencia(2025, "Cusco", "Puno"))
  g <- general_diferencia(2025, "Puno", "Cusco", pilar = "SAL")
  expect_equal(nrow(g$data), 7)
  expect_dibuja(g)
  expect_equal(
    general_diferencia(2025, "Puno", "Cusco", pilar = "GEN")$labels$title,
    "Diferencia del puntaje general"
  )
})
