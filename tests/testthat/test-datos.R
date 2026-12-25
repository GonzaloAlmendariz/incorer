test_that("una edición inexistente produce un error y no la base completa", {
  usar_base_sintetica()
  expect_error(leer_incore(edicion = 2014, verbose = FALSE), "no contiene 2014")
  expect_error(general_barras(2014), "no contiene 2014")
})

test_that("leer_total avisa cuando la edición ocupa el lugar de la ruta", {
  expect_error(leer_total(2025), "edicion = 2025")
})

test_that("leer_incore devuelve solo puntajes y leer_total devuelve todo", {
  usar_base_sintetica()
  puntajes <- leer_incore(edicion = 2025, indicador = "EDU2", verbose = FALSE)
  todo <- leer_total(edicion = 2025, indicador = "EDU2", verbose = FALSE)
  expect_equal(nrow(puntajes), 26)
  expect_equal(nrow(todo), 52)
  expect_true(all(puntajes$valor <= 10))
})

test_that("un indicador se reconoce por código, número y nombre", {
  usar_base_sintetica()
  leer <- function(x) {
    leer_incore(edicion = 2025, indicador = x, verbose = FALSE)
  }
  expect_equal(leer("5.2"), leer("EDU2"))
  expect_equal(leer("Logro educativo en primaria en lectura"), leer("EDU2"))
})

test_that("la base puede ser un archivo de Excel", {
  skip_if_not_installed("writexl")
  archivo <- withr::local_tempfile(fileext = ".xlsx")
  writexl::write_xlsx(base_sintetica(2024:2025), archivo)
  incore_base(archivo)
  withr::defer(incore_base("inicial"))
  expect_equal(catalogo_anio()$codigo[1], "2016")
  expect_equal(nrow(general_tabla(2024:2025)), 25)
  expect_equal(catalogo_anio()$codigo, c("2024", "2025"))
})

test_that("una base sin las columnas del INCORE se rechaza", {
  expect_error(incore_base(data.frame(a = 1)), "Faltan")
  expect_error(incore_base("no-existe.xlsx"), "No existe")
})

test_that("la base se descarga una sola vez", {
  skip_if_not_installed("writexl")
  origen <- withr::local_tempfile(fileext = ".xlsx")
  writexl::write_xlsx(base_sintetica(2025), origen)
  withr::local_options(incorer.cache = withr::local_tempdir())
  veces <- 0
  local_mocked_bindings(
    download.file = function(url, destfile, ...) {
      veces <<- veces + 1
      file.copy(origen, destfile, overwrite = TRUE)
      0L
    },
    .package = "utils"
  )
  incore_base("https://ejemplo.pe/base.xlsx")
  withr::defer(incore_base("inicial"))
  general_tabla(2025)
  general_tabla(2025)
  expect_equal(veces, 1)
  incore_actualizar()
  general_tabla(2025)
  expect_equal(veces, 2)
})

test_that("una descarga fallida no queda guardada", {
  carpeta <- withr::local_tempdir()
  withr::local_options(incorer.cache = carpeta)
  local_mocked_bindings(
    download.file = function(url, destfile, ...) {
      writeLines("error", destfile)
      0L
    },
    .package = "utils"
  )
  incore_base("https://ejemplo.pe/base.xlsx")
  withr::defer(incore_base("inicial"))
  expect_error(general_tabla(2025), "No se pudo descargar")
  expect_length(list.files(carpeta), 0)
})
