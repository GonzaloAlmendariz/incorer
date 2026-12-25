test_that("los grupos se combinan con exclusiones", {
  costa <- resolver_regiones_grupos(c("gr_costa", "-Lima*"))
  expect_false("Lima*" %in% costa)
  expect_true("Lima Provincias" %in% costa)
  expect_equal(resolver_regiones_grupos(c("AQP", "Cusco")),
               c("Arequipa", "Cusco"))
})

test_that("una región desconocida produce un error", {
  expect_error(resolver_regiones_grupos("Atlántida"))
})

test_that("se pueden crear grupos propios", {
  antes <- incorer_get_region_groups()
  withr::defer(incorer_set_region_groups(antes, replace = TRUE))
  incorer_set_region_groups(list(gr_prueba = c("PUN", "Cusco")))
  expect_setequal(resolver_regiones_grupos("gr_prueba"), c("Puno", "Cusco"))
  expect_true("gr_costa" %in% names(incorer_get_region_groups()))
})

test_that("el mapa incluido contiene las 25 regiones", {
  regiones <- setdiff(catalogo_region()$nombre, "Perú")
  expect_setequal(peru_mapa$region, regiones)
})
