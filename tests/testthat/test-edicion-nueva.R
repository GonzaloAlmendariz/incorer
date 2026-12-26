# Una edición nueva puede agregar, retirar, renombrar o renumerar indicadores.
base_2026 <- function(cambiar) {
  base <- base_sintetica(2024:2026)
  nueva <- base$Edición == 2026
  rbind(base[!nueva, ], cambiar(base[nueva, ]))
}
usar <- function(base, env = parent.frame()) {
  suppressMessages(incore_base(base))
  withr::defer(incore_base("inicial"), envir = env)
}
codigos_2026 <- function(base) {
  usar(base)
  df <- suppressMessages(leer_incore(edicion = 2026, agregar_codigos = TRUE,
                                     verbose = FALSE))
  df <- unique(df[c("indicador", "ind_cod")])
  stats::setNames(df$ind_cod, df$indicador)
}

test_that("si se retira un indicador, los renumerados conservan su código", {
  base <- base_2026(function(x) {
    x <- x[!startsWith(x$Indicador, "1.2 "), ]
    for (k in 3:7) {
      x$Indicador <- sub(paste0("^1\\.", k, " "), paste0("1.", k - 1, " "),
                         x$Indicador)
    }
    x
  })
  codigos <- codigos_2026(base)
  expect_equal(codigos[["1.2 Gasto real pre cápita mensual"]], "ECO3")
  expect_equal(codigos[["1.6 Billeteras digitales"]], "ECO7")
  expect_false("ECO2" %in% codigos)
  # El número lleva al indicador vigente.
  usar(base)
  expect_equal(names(valor_tabla(2026, "ECO", "1.2"))[2], "ECO3_2026")
})

test_that("un indicador nuevo recibe un código propio y entra en su pilar", {
  usar(base_2026(function(x) {
    nuevo <- x[startsWith(x$Indicador, "2.7 "), ]
    nuevo$Indicador <- "2.8 Teletrabajo"
    # Mismo número que en 2025, pero otro contenido.
    otro <- startsWith(x$Indicador, "4.7 ")
    x$Indicador[otro] <- "4.7 Esperanza de vida"
    x$Unidad[otro & x$Unidad != "Puntaje del 0 al 10"] <- "Años"
    rbind(x, nuevo)
  }))
  dic <- catalogo_indicadores()
  expect_equal(dic$etiqueta[dic$codigo == "LAB8"], "Teletrabajo")
  expect_equal(dic$etiqueta[dic$codigo == "SAL8"], "Esperanza de vida")
  expect_equal(dic$pilar_cod[dic$codigo == "SAL8"], "SAL")
  expect_true("LAB8_2026" %in% names(valor_tabla(2026, "LAB")))
  expect_true("LAB8" %in% .explorador_datos()$indicadores$c)
})

test_that("un cambio de redacción conserva el código y se informa", {
  base <- base_2026(function(x) {
    x$Indicador <- sub("^3.4 .*", "3.4 Agua con cloro residual", x$Indicador)
    x
  })
  withr::defer(incore_base("inicial"))
  expect_message(incore_base(base), "Agua con cloro residual \\(INF4\\)")
  df <- .leer_base()
  expect_equal(unique(df$ind_cod[df$indicador == "3.4 Agua con cloro residual"]),
               "INF4")
})

test_that("la base puede tener otros encabezados, otra hoja y coma decimal", {
  skip_if_not_installed("writexl")
  base <- base_sintetica(2025:2026)
  esperado <- base$Valor
  base$Valor <- sub(".", ",", format(base$Valor, digits = 15, trim = TRUE),
                    fixed = TRUE)
  names(base) <- c("Año de edición", "Pilar", "Indicador", "Unidad de medida",
                   "Fuente", "Notas", "Departamento", "Código", "Valor",
                   "Puesto", "Año del dato")
  base$Departamento[base$Departamento == "Lima*"] <- "Lima Metropolitana y Callao"
  texto <- rbind(c("Base de datos", rep(NA, 10)), names(base),
                 as.matrix(base))
  archivo <- withr::local_tempfile(fileext = ".xlsx")
  writexl::write_xlsx(list(Portada = data.frame(x = "INCORE"),
                           Datos = as.data.frame(texto)),
                      archivo, col_names = FALSE)
  incore_base(archivo)
  withr::defer(incore_base("inicial"))
  df <- .leer_base()
  expect_equal(df$valor, esperado, tolerance = 1e-9)
  expect_equal(sum(is.na(df$ind_cod)), 0)
  expect_setequal(unique(df$region), catalogo_region()$nombre)
})

test_that("un archivo ajeno no reemplaza la base en uso", {
  skip_if_not_installed("writexl")
  archivo <- withr::local_tempfile(fileext = ".xlsx")
  writexl::write_xlsx(data.frame(a = 1:3), archivo)
  antes <- incore_base()
  expect_error(incore_base(archivo), "columnas esperadas")
  expect_identical(incore_base(), antes)
})
