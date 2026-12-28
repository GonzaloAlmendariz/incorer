test_that("el explorador se genera en un solo archivo", {
  usar_base_sintetica()
  archivo <- withr::local_tempfile(fileext = ".html")
  expect_invisible(explorar_incore(archivo, abrir = FALSE))
  texto <- paste(readLines(archivo, encoding = "UTF-8", warn = FALSE),
                 collapse = "\n")
  # Todas las partes de la plantilla se reemplazaron.
  expect_no_match(texto, "\\{\\{[A-Z]+\\}\\}")
  # La página no depende de archivos externos.
  expect_no_match(texto, "src=\"https?://|<link[^>]+href=\"https?://")
  expect_no_match(texto, "@import|url\\([\"']?https?://")
  datos <- sub("</script>.*", "",
               sub(".*<script type=\"application/json\" id=\"datos\">", "",
                   texto))
  datos <- jsonlite::fromJSON(datos)
  expect_equal(datos$ediciones, 2020:2025)
  expect_error(explorar_incore("explorador.pdf"), ".html")
  expect_error(explorar_incore("carpeta-inexistente/x.html"), "carpeta")
})

test_that("los datos del explorador coinciden con las tablas del paquete", {
  usar_base_sintetica()
  datos <- incorer:::.explorador_datos()
  fila <- which(datos$ediciones == 2025)
  cusco <- which(datos$regiones$n == "Cusco")
  expect_length(datos$regiones$c, 25)
  expect_length(datos$mapa$trazos, 25)
  expect_true(all(startsWith(datos$mapa$trazos, "M")))
  expect_named(datos$valor, datos$indicadores$c)

  # En la base sintética el valor es 100 veces el puntaje.
  expect_equal(datos$valor$SAL2, datos$puntaje$SAL2 * 100, tolerance = 1e-6)
  sim <- simular_puntaje(2025, "Cusco", c(SAL2 = 500))
  expect_equal(datos$puntaje$SAL2[fila, cusco], sim$puntaje_actual[1])
  expect_equal(datos$puntaje$GEN[fila, cusco], sim$puntaje_actual[3],
               tolerance = 1e-6)
  escala <- datos$escala$SAL2[fila, ]
  expect_equal(escala[1] + escala[2] * 500, sim$puntaje_simulado[1])
  expect_length(datos$otra_escala, 0)
})

test_that("el resumen en una página incluye la fuente y se imprime en A4", {
  usar_base_sintetica()
  archivo <- withr::local_tempfile(fileext = ".html")
  suppressMessages(explorar_incore(archivo, abrir = FALSE))
  pagina <- paste(readLines(archivo, encoding = "UTF-8", warn = FALSE), collapse = "\n")
  expect_match(pagina, "Resumen en una página", fixed = TRUE)
  expect_match(pagina, "size: A4 portrait", fixed = TRUE)
  expect_match(pagina, "${D.fuente} incoreperu.pe", fixed = TRUE)
})

test_that("el explorador incluye el valor nacional y los puestos que no siguen el puntaje", {
  usar_base_sintetica()
  datos <- incorer:::.explorador_datos()
  expect_named(datos$nacional, datos$indicadores$c)
  expect_true(all(lengths(datos$nacional) == length(datos$ediciones)))

  regiones <- data.frame(codigo = c("A", "B"), nombre = c("Alfa", "Beta"))
  puntajes <- data.frame(edicion = 2025, pilar_cod = "ECO", ind_cod = "GEN",
                         region = c("Alfa", "Beta"), valor = c(7.8, 7.7),
                         posicion = c(2L, 1L))
  distintos <- incorer:::.otro_puesto(puntajes, regiones)
  expect_equal(distintos$r, c("A", "B"))
  expect_equal(distintos$k, c(2, 1))
  expect_equal(distintos$calculado, c(1, 2))
})

test_that("cada pantalla de Análisis tiene su explicación y su figura", {
  leer <- function(x) {
    paste(readLines(system.file("explorador", x, package = "incorer"),
                    encoding = "UTF-8", warn = FALSE), collapse = "\n")
  }
  explicacion <- leer("explicacion.js")
  pantallas <- leer("pantallas.js")
  for (p in c("matriz", "relacion", "brechas", "simulador", "ponderacion")) {
    expect_match(explicacion, paste0("\n  ", p, "\\(\\) \\{"))
    expect_match(explicacion, paste0("\n  ", p, ": \\(\\) =>"))
  }
  expect_length(gregexpr("return `${explicacion()}", pantallas, fixed = TRUE)[[1]], 5)
})

test_that("cada pilar tiene su icono y las pantallas muestran los niveles del índice", {
  pantallas <- paste(readLines(system.file("explorador", "pantallas.js", package = "incorer"),
                               encoding = "UTF-8", warn = FALSE), collapse = "\n")
  zonas <- regmatches(pantallas, regexpr("(?s)const zonas = \\{.*?\n\\};", pantallas, perl = TRUE))
  for (p in c("GEN", catalogo_pilar()$codigo)) expect_match(zonas, paste0(p, ': "M'), fixed = TRUE)
  expect_length(gregexpr("${niveles(", pantallas, fixed = TRUE)[[1]], 5)
})
