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

test_that("si falla la actualización, la copia guardada se conserva", {
  skip_if_not_installed("writexl")
  withr::local_options(incorer.cache = withr::local_tempdir())
  local_mocked_bindings(
    download.file = function(url, destfile, ...) {
      writexl::write_xlsx(base_sintetica(2025), destfile)
      0L
    },
    .package = "utils"
  )
  incore_base("https://ejemplo.pe/base.xlsx")
  withr::defer(incore_base("inicial"))
  local_mocked_bindings(download.file = function(...) 1L, .package = "utils")
  expect_error(suppressMessages(incore_actualizar()), "Se conserva la copia anterior")
  expect_true(file.exists(.copia_guardada("https://ejemplo.pe/base.xlsx")))
  expect_s3_class(general_tabla(2025), "tbl_df")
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
  antes <- incore_base()
  expect_error(incore_base("https://ejemplo.pe/base.xlsx"),
               "No se pudo descargar")
  expect_identical(incore_base(), antes)
  expect_length(list.files(carpeta), 0)
})

test_that("la opción incorer.base fija la base inicial", {
  skip_if_not_installed("writexl")
  incore_base("inicial")
  withr::defer(incore_base("inicial"))
  archivo <- withr::local_tempfile(fileext = ".xlsx")
  writexl::write_xlsx(base_sintetica(2024:2027), archivo)
  withr::local_options(incorer.base = archivo)
  expect_equal(catalogo_anio()$codigo, as.character(2024:2027))
  expect_match(citar_incore(), "2027")
  expect_equal(incore_base(), archivo)
  incore_base(base_sintetica())
  expect_match(citar_incore(), "2025")
  incore_base("inicial")
  expect_equal(max(general_tabla()$puntaje_2027), max(general_tabla(2027)$puntaje_2027))
})

test_that("una ruta relativa sirve aunque cambie la carpeta de trabajo", {
  skip_if_not_installed("writexl")
  withr::defer(incore_base("inicial"))
  carpeta <- withr::local_tempdir()
  otra    <- withr::local_tempdir()
  withr::local_dir(carpeta)
  writexl::write_xlsx(base_sintetica(2024:2025), "base año.xlsx")
  incore_base("base año.xlsx")
  withr::with_dir(otra, expect_equal(nrow(general_tabla(2025)), 25L))
  withr::with_dir(otra, expect_equal(incore_base(),
                                     normalizePath(file.path(carpeta, "base año.xlsx"),
                                                   winslash = "/")))

  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available("2.0"))
  incore_base("inicial")
  withr::local_options(incorer.base = "base año.xlsx")
  informe_region("Puno", 2025, archivo = "puno.html", abrir = FALSE)
  expect_true(file.exists("puno.html"))
})

test_that("la cita no necesita descargar la base", {
  incore_base("inicial")
  withr::local_options(incorer.cache = withr::local_tempdir())
  local_mocked_bindings(.descargar_base = function(...) stop("sin conexión"))
  expect_match(citar_incore(), "2025")
})

test_that("las filas repetidas al unir dos archivos se usan una vez", {
  withr::defer(incore_base("inicial"))
  base   <- base_sintetica()
  incore_base(base)
  tabla  <- general_tabla(2025)
  otra   <- base[base$`Edición` == 2025, ]
  expect_warning(incore_base(rbind(base, otra)), "filas repetidas\\. Se usa la primera")
  expect_equal(general_tabla(2025), tabla)
  otra$Valor <- otra$Valor + 1
  expect_warning(incore_base(rbind(base, otra)), "con otro valor")
  expect_equal(general_tabla(2025), tabla)
})

test_that("los números escritos como texto se leen con sus separadores", {
  expect_equal(.a_numero(c("12,5", "1,234.5", "1.234,5", "12.5 %", "-3,2", " 7 ", "1 234")),
               c(12.5, 1234.5, 1234.5, 12.5, -3.2, 7, 1234))
  expect_silent(vacios <- .a_numero(c("n. d.", "-", "", "s/d", NA)))
  expect_true(all(is.na(vacios)))
  expect_warning(.a_numero(c("5", "en revisión")), "no son números: en revisión")
})
