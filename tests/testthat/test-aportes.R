# Puntaje general sin redondear.
general_de <- function(edicion, region) {
  df <- .datos("puntaje", edicion, "GEN", "GEN")
  df$valor[df$region == region]
}

expect_suma <- function(x, cambio, tolerancia = 1e-8) {
  expect_equal(x$aporte[x$nivel == "General"], cambio, tolerance = tolerancia)
  expect_equal(sum(x$aporte[x$nivel == "Pilar"]), cambio, tolerance = tolerancia)
  ind <- x[x$nivel == "Indicador", ]
  suma <- tapply(ind$aporte, substr(ind$codigo, 1, 3), sum)
  pilar <- x[x$nivel == "Pilar", ]
  expect_equal(as.numeric(suma[pilar$codigo]), pilar$aporte, tolerance = tolerancia)
}

test_that("los aportes suman el cambio del puntaje general", {
  usar_base_sintetica()
  x <- cambio_region(2023, 2025, "PUN")
  expect_suma(x, general_de(2025, "Puno") - general_de(2023, "Puno"))
  expect_false(.lista_distinta %in% x$nombre)
  # Si se omite `hasta`, se usa la edición más reciente.
  expect_equal(cambio_region(2023, region = "Puno"), x)
})

test_that("el cambio por indicador es el promedio del de cada región", {
  usar_base_sintetica()
  x <- cambio_indicadores(2023, 2025)
  regiones <- setdiff(catalogo_region()$nombre, "Perú")
  antes <- vapply(regiones, general_de, numeric(1), edicion = 2023)
  ahora <- vapply(regiones, general_de, numeric(1), edicion = 2025)
  expect_equal(sum(x$aporte), mean(ahora - antes), tolerance = 1e-8)
  expect_true(all(x$suben + x$bajan + x$iguales == 25))
  # Con una sola región coincide con cambio_region().
  una <- cambio_region(2023, 2025, "Puno")
  una <- una[una$nivel == "Indicador", ]
  x <- cambio_indicadores(2023, 2025, "Puno")
  expect_equal(x$aporte[match(una$codigo, x$codigo)], una$aporte, tolerance = 1e-8)
})

test_that("el efecto de un indicador nuevo se separa del cambio de la región", {
  base <- base_sintetica()
  nuevo <- base$Edición == 2024 & grepl("^3\\.4", base$Indicador)
  expect_gt(sum(nuevo), 0)
  base <- base[!nuevo, ]
  incore_base(base)
  withr::defer(incore_base("inicial"))
  # Los pilares publicados de la base sintética incluyen el indicador retirado, y
  # aquí solo se comprueba el reparto dentro del pilar.
  x <- cambio_region(2024, 2025, "Cusco")
  fila <- x[x$nombre == .lista_distinta, ]
  expect_equal(nrow(fila), 1)
  pilar <- x[x$nivel == "Pilar" & x$codigo == fila$codigo, ]
  propios <- x[x$nivel == "Indicador" & startsWith(x$codigo, fila$codigo), ]
  expect_equal(sum(propios$aporte), pilar$aporte, tolerance = 1e-8)
  todos <- cambio_indicadores(2024, 2025, "Cusco")
  expect_equal(todos$aporte[todos$nombre == .lista_distinta], fila$aporte,
               tolerance = 1e-8)
})

test_that("se señalan los datos repetidos y los que ya estaban en el límite", {
  base <- base_sintetica()
  valor <- function(ed, patron, unidad) {
    base$Edición == ed & grepl(patron, base$Indicador) & grepl(unidad, base$Unidad)
  }
  orden <- function(i) which(i)[order(base$Región[i])]
  for (u in c("Puntaje", "Porcentaje")) {
    base$Valor[orden(valor(2025, "^3\\.1", u))] <- base$Valor[orden(valor(2024, "^3\\.1", u))]
  }
  incore_base(base)
  withr::defer(incore_base("inicial"))
  x <- cambio_region(2024, 2025, "Cusco")
  repetido <- x[x$situacion %in% "Dato repetido", ]
  expect_equal(nrow(repetido), 1)
  expect_equal(repetido$aporte, 0)

  limite <- .situacion_cambio(
    data.frame(codigo = "SAL1", a = 10, b = 10, va = 95, vb = 97),
    list(data.frame(ind_cod = "SAL1", region = c("Cusco", "Puno"), valor = c(95, 1)),
         data.frame(ind_cod = "SAL1", region = c("Cusco", "Puno"), valor = c(97, 2)))
  )
  expect_equal(limite, "Límite de la escala")
})

test_that("con la base real, el cambio es el publicado en todas las ediciones", {
  skip_if(!nzchar(Sys.getenv("INCORE_BASE")))
  incore_base(Sys.getenv("INCORE_BASE"))
  withr::defer(incore_base("inicial"))
  for (e in 2017:2025) {
    expect_suma(cambio_region(e - 1, e, "Puno"),
                general_de(e, "Puno") - general_de(e - 1, "Puno"), 1e-5)
  }
  x <- cambio_region(2024, 2025, "Puno")
  expect_setequal(x$codigo[x$situacion %in% "Dato repetido"],
                  c("INF4", "INF5", "INS7"))
})

test_that("general_aportes() dibuja pilares e indicadores", {
  usar_base_sintetica()
  expect_dibuja(general_aportes(2024, 2025, "Cusco"))
  g <- general_aportes(2020, region = "Puno", pilar = "SAL")
  expect_equal(nrow(g$data), 7)
  expect_dibuja(g)
  expect_equal(general_aportes(2024, 2025, "Puno", pilar = "GEN")$labels$title,
               "Cambio del puntaje general, Puno")
  expect_error(cambio_region(2025, 2024, "Puno"), "anterior")
})

test_that("el informe describe el cambio desde la edición anterior", {
  usar_base_sintetica()
  texto <- .texto_cambio("Cusco", 2024, 2025)
  expect_match(texto, "en 2024 a .* en 2025")
  expect_match(texto, "cálculo propio")
  expect_equal(.enumerar(c("a", "b", "c")), "a, b y c")
  expect_equal(.enumerar(c("Anemia", "Ingreso")), "Anemia e Ingreso")
  expect_equal(.enumerar("a"), "a")
  expect_equal(.enumerar(character()), "")
  expect_dibuja(.g_aportes_informe("Cusco", 2024, 2025))
})

test_that("las marcas de un eje no se redondean", {
  expect_equal(.decimales_eje(c(-0.05, 0, 0.05)), 2)
  expect_equal(.decimales_eje(c(NA, -0.025, 0)), 3)
})
