# Se ejecuta solo si la variable de entorno INCORE_BASE tiene la ruta de la base
# publicada por el IPE.
test_that("la base publicada se lee completa", {
  ruta <- Sys.getenv("INCORE_BASE")
  skip_if(!nzchar(ruta), "INCORE_BASE no está definida")
  incore_base(ruta)
  withr::defer(incore_base("inicial"))
  ultima <- max(as.integer(unique(leer_total(verbose = FALSE)$edicion)))
  df <- leer_incore(edicion = ultima, agregar_codigos = TRUE, verbose = FALSE)
  expect_equal(length(unique(df$region)), 26)
  expect_setequal(unique(df$ind_cod), catalogo_indicadores()$codigo)
  expect_false(anyNA(df$pilar_cod))
})
