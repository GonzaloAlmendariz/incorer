# IncoreR Web repite en JavaScript los cálculos del paquete. Aquí se comparan los dos
# resultados con los mismos datos. Necesita Node.js.

# Ejecuta calculos.js con los datos de la base cargada y devuelve el resultado de
# cada expresión.
calcular_en_js <- function(expresiones, env = parent.frame()) {
  node <- Sys.which("node")
  skip_if(!nzchar(node), "Node.js no está instalado")
  calculos <- system.file("explorador", "calculos.js", package = "incorer")
  datos    <- withr::local_tempfile(fileext = ".json", .local_envir = env)
  codigo   <- withr::local_tempfile(fileext = ".js", .local_envir = env)
  salida   <- withr::local_tempfile(fileext = ".json", .local_envir = env)
  escribir <- function(x, archivo) writeLines(enc2utf8(x), archivo, useBytes = TRUE)
  ruta     <- function(x) jsonlite::toJSON(normalizePath(x, "/", FALSE), auto_unbox = TRUE)

  escribir(incorer:::.explorador_json(), datos)
  escribir(c(
    "const fs = require('fs');",
    readLines(calculos, encoding = "UTF-8", warn = FALSE),
    paste0("const I = crearIndice(JSON.parse(fs.readFileSync(", ruta(datos), ", 'utf8')));"),
    paste0("fs.writeFileSync(", ruta(salida), ", JSON.stringify({",
           paste0(names(expresiones), ": ", expresiones, collapse = ", "), "}));")
  ), codigo)
  estado <- system2(node, shQuote(codigo))
  expect_equal(estado, 0)
  jsonlite::fromJSON(salida)
}

codigo_de <- function(region) {
  dic <- catalogo_region()
  dic$codigo[match(region, dic$nombre)]
}

usar_base_aleatoria <- function(env = parent.frame()) {
  incore_base(base_sintetica(2022:2025, semilla = 28))
  withr::defer(incore_base("inicial"), envir = env)
}

test_that("ponderación, métodos y consistencia coinciden con IncoreR Web", {
  usar_base_aleatoria()
  js <- calcular_en_js(c(
    regiones     = "I.datos.regiones.map((r) => r.c)",
    ponderado    = "I.ponderar(2025, [2, 1, 1, 0.5, 1, 0])",
    rangos       = "I.rangos(2025, 0.5)",
    metodos      = "I.metodosDe(2025)",
    consistencia = "I.consistenciaDe(2025)"
  ))
  en_orden <- function(tabla) tabla[match(js$regiones, codigo_de(tabla$region)), ]

  pesos <- stats::setNames(c(2, 1, 1, 0.5, 1, 0), incorer:::.pilares)
  r <- en_orden(ponderar_pilares(2025, pesos))
  expect_equal(js$ponderado, r$puntaje, tolerance = 1e-5)

  r <- en_orden(rango_puestos(2025))
  expect_equal(js$rangos$mejor, r$puesto_mejor)
  expect_equal(js$rangos$menor, r$puesto_menor)
  expect_equal(js$rangos$conserva, r$conserva, tolerance = 1e-9)

  r <- en_orden(comparar_metodos(2025))
  expect_equal(js$metodos$publicado, r$puesto)
  expect_equal(js$metodos$geometrica, r$media_geometrica)
  expect_equal(js$metodos$z, r$puntuacion_z)
  expect_equal(js$metodos$extremos, r$minimo_maximo)
  expect_equal(js$metodos$orden, r$orden)
  expect_equal(js$metodos$sinUno$mejor, r$sin_uno_mejor)
  expect_equal(js$metodos$sinUno$menor, r$sin_uno_menor)
  expect_equal(js$metodos$rango$menor, r$puesto_menor)

  r <- consistencia_pilares(2025)
  ind <- do.call(rbind, js$consistencia$indicadores)
  i <- match(r$codigo, ind$c)
  expect_equal(ind$pilar[i], r$con_su_pilar, tolerance = 1e-5)
  expect_equal(ind$general[i], r$con_el_general, tolerance = 1e-5)
  expect_equal(js$consistencia$alfa, unique(r$alfa), tolerance = 1e-5)
})

test_that("cambios, diferencias y brechas coinciden con IncoreR Web", {
  usar_base_aleatoria()
  js <- calcular_en_js(c(
    regiones   = "I.datos.regiones.map((r) => r.c)",
    cambio     = "I.cambio(2022, 2025, 'PUN')",
    promedio   = "I.cambioPromedio(2022, 2025)",
    diferencia = "I.diferencia(2025, 'PUN', 'CUS')",
    brechas    = "I.brechas(2022, 2025)",
    simulado   = "I.simular(2025, 'PUN', { SAL2: 900, INF1: 100 })",
    similares  = "I.similares(2025, 'PUN')"
  ))

  r <- cambio_region(2022, 2025, "Puno")
  pilar <- r[r$nivel == "Pilar", ]
  expect_equal(js$cambio$total, r$aporte[1], tolerance = 1e-5)
  expect_equal(js$cambio$pilares$aporte, pilar$aporte[match(js$cambio$pilares$p, pilar$codigo)],
               tolerance = 1e-5)
  expect_equal(js$cambio$indicadores$aporte,
               r$aporte[match(js$cambio$indicadores$c, r$codigo)], tolerance = 1e-5)
  # EDU3 no tiene dato en la primera edición: su efecto va en una fila aparte.
  lista <- r$aporte[r$nombre == "Cambio en la lista de indicadores"]
  expect_equal(js$cambio$pilares$lista[js$cambio$pilares$p == "EDU"], lista, tolerance = 1e-5)

  r <- cambio_indicadores(2022, 2025)
  i <- match(js$promedio$indicadores$c, r$codigo)
  expect_equal(js$promedio$indicadores$aporte, r$aporte[i], tolerance = 1e-5)
  expect_equal(js$promedio$indicadores$suben, r$suben[i])
  expect_equal(js$promedio$indicadores$bajan, r$bajan[i])
  expect_equal(js$promedio$total, sum(r$aporte), tolerance = 1e-5)

  r <- diferencia_regiones(2025, "Puno", "Cusco")
  expect_equal(js$diferencia$total, r$aporte[1], tolerance = 1e-5)
  expect_equal(js$diferencia$indicadores$aporte,
               r$aporte[match(js$diferencia$indicadores$c, r$codigo)], tolerance = 1e-5)

  columnas <- c("codigo", "edicion", "brecha")
  r <- rbind(brecha_regiones(2022:2025)[columnas],
             brecha_regiones(2022:2025, pilar = "SAL")[columnas])
  r <- unique(r)
  for (codigo in c("GEN", "EDU", "SAL2")) {
    propio <- r[r$codigo == codigo, ]
    expect_equal(js$brechas$de[[codigo]]$niveles$brecha, propio$brecha[order(propio$edicion)],
                 tolerance = 1e-5)
  }

  r <- simular_puntaje(2025, "Puno", c(SAL2 = 900, INF1 = 100))
  i <- match(js$simulado$codigo, r$codigo)
  expect_equal(js$simulado$luego, r$puntaje_simulado[i], tolerance = 1e-5)
  expect_equal(js$simulado$puestoLuego, r$puesto_simulado[i])

  # La primera fila es la propia región y la distancia se redondea a centésimas.
  r <- regiones_similares("Puno", 2025)[-1, ]
  expect_equal(js$similares$r, codigo_de(r$region))
  expect_equal(round(js$similares$distancia, 2), r$distancia)
})
