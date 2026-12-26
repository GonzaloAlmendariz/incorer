# Base de prueba con la edición 2026, los dos indicadores que el IPE nombra de otra
# forma en esa edición y uno que repite el dato anterior.
base_2026 <- function() {
  df <- base_sintetica(2023:2026)
  nuevos <- c(INF4 = "3.4 Agua con adecuado nivel de cloro residual",
              INS7 = "6.7 Comisarías correctamente equipadas")
  for (i in names(nuevos)) {
    numero <- substr(nuevos[[i]], 1, 3)
    cambia <- df$Edición == 2026 & startsWith(df$Indicador, numero)
    df$Indicador[cambia] <- nuevos[[i]]
  }
  valor <- df$Unidad == "Porcentaje de prueba" & startsWith(df$Indicador, "5.2")
  df$Valor[valor & df$Edición == 2025] <- df$Valor[valor & df$Edición == 2024]
  df$Nota[startsWith(df$Indicador, "6.3")] <-
    "Proyectos viables. Actualización 10/06/2031"
  df
}

usar_base_2026 <- function(env = parent.frame()) {
  incore_base(base_2026())
  withr::defer(incore_base("inicial"), envir = env)
}

test_that("una base con la edición 2026 usa sus nombres de indicadores", {
  usar_base_2026()
  expect_equal(max(general_tabla(2026)$puntaje_2026) > 0, TRUE)
  dic <- catalogo_indicadores()
  expect_equal(dic$etiqueta[dic$codigo == "INS7"],
               "Comisarías correctamente equipadas")
  # El nombre anterior y el nuevo identifican al mismo indicador.
  for (x in c("Comisarías en buen estado", "Comisarías correctamente equipadas",
              "INS7", "IS7", "6.7")) {
    expect_equal(unique(leer_incore(edicion = 2026, indicador = x,
                                    agregar_codigos = TRUE,
                                    verbose = FALSE)$ind_cod), "INS7")
  }
  expect_equal(catalogo_anio()$codigo, as.character(2023:2026))
  incore_base("inicial")
  dic <- catalogo_indicadores()
  expect_equal(dic$etiqueta[dic$codigo == "INS7"], "Comisarías en buen estado")
})

test_that("fuentes_indicadores informa notas y datos repetidos", {
  usar_base_2026()
  todos <- fuentes_indicadores()
  expect_equal(nrow(todos), 42)
  expect_equal(unique(todos$edicion), 2026)
  expect_equal(todos$nota[todos$codigo == "INS3"], "Proyectos viables.")
  lectura <- fuentes_indicadores("EDU2", 2023:2026)
  expect_equal(lectura$repite_anterior, c(NA, FALSE, TRUE, FALSE))
  expect_error(fuentes_indicadores("GEN"), "fuente propia")
})

test_that("citar_incore devuelve los tres formatos", {
  usar_base_2026()
  expect_match(citar_incore(), "(2026)", fixed = TRUE)
  expect_match(citar_incore(2025, "nota"), "^Fuente: INCORE 2025")
  expect_match(citar_incore(2025, "bibtex"), "^@misc\\{incore2025,")
  expect_error(citar_incore("x"), "año")
  expect_match(format(citation("incorer"), style = "text"), "Almendariz",
               all = FALSE)
})

test_that("explorar_incore abre en la pantalla elegida", {
  usar_base_2026()
  inicio <- incorer:::.explorador_inicio
  expect_equal(inicio(), "#/inicio")
  expect_equal(inicio(region = "Cusco"), "#/region?r=CUS")
  expect_equal(inicio("Cusco", "SA2", 2025), "#/panorama?e=2025&d=SAL2&r=CUS")
  expect_equal(inicio(indicador = "Salud", pantalla = "matriz"),
               "#/matriz?d=SAL")
  expect_error(inicio(pantalla = "otra"), "pantalla")
  expect_error(inicio(edicion = 2010), "Ediciones disponibles")
})

test_that("la fuente aparece en los gráficos de puntajes y de valores", {
  usar_base_2026()
  graficos <- list(general_barras(2026), general_largo(2023:2026),
                   indc_barras(2026, indicador = "SAL2"),
                   valor_barras(2026, indicador = "SAL2"),
                   valor_largo(2023:2026, "SAL", "SAL2"),
                   bivalor_dispersion(2026, "SAL2", "EDU2"))
  for (g in graficos) {
    expect_match(gsub("[\\s\u00a0]+", " ", g$labels$caption, perl = TRUE),
                 "Fuente: INCORE 2026, Instituto Peruano de Economía",
                 fixed = TRUE)
  }
  expect_match(gsub("\n", " ", valor_barras(2026, indicador = "SAL2")$labels$caption),
               "con datos de")
})
