# Base sintética con la estructura del Excel del IPE. No contiene datos reales.
#
# El valor original de cada indicador es 100 veces su puntaje. Así, una función
# que mezcle ambos devuelve un número reconocible.
base_sintetica <- function(ediciones = 2020:2025) {
  regiones <- catalogo_region()
  regiones <- regiones[regiones$codigo != "PER", ]
  indicadores <- catalogo_indicadores()

  filas <- expand.grid(r = seq_len(nrow(regiones)),
                       i = seq_len(nrow(indicadores)),
                       edicion = ediciones)
  puntaje <- 1 + ((filas$r * 7 + filas$i * 3 + filas$edicion) %% 80) / 10
  general <- indicadores$codigo[filas$i] == "GEN"
  comunes <- data.frame(
    Edición = filas$edicion,
    Pilar = ifelse(general,
                   paste("Índice de Competitividad Regional", filas$edicion),
                   indicadores$pilar_nom[filas$i]),
    Indicador = indicadores$nombre[filas$i],
    Unidad = "Puntaje del 0 al 10",
    Fuente = "Prueba",
    Nota = NA,
    Región = regiones$nombre[filas$r],
    Etiqueta = regiones$codigo[filas$r],
    Valor = puntaje,
    Posición = NA,
    Año = filas$edicion - 1,
    check.names = FALSE
  )

  # Cada pilar tiene también su puntaje general.
  pilares <- catalogo_pilar()$nombre[-1]
  por_pilar <- do.call(rbind, lapply(pilares, function(p) {
    df <- comunes[general, ]
    df$Pilar <- p
    df$Valor <- 1 + (df$Valor * 10 + 13 * match(p, pilares)) %% 80 / 10
    df
  }))
  valores <- comunes[!general, ]
  valores$Unidad <- "Porcentaje de prueba"
  valores$Valor <- valores$Valor * 100

  base <- rbind(comunes, por_pilar, valores)
  llaves <- base[c("Edición", "Pilar", "Indicador", "Unidad", "Fuente", "Nota",
                   "Año")]
  # La fila nacional tiene un valor propio, distinto del promedio.
  peru <- unique(llaves)
  peru$Región <- "Perú"
  peru$Etiqueta <- "PER"
  peru$Valor <- ifelse(peru$Unidad == "Puntaje del 0 al 10", 9.9, 990)
  peru$Posición <- NA
  rbind(base, peru[names(base)])
}

usar_base_sintetica <- function(env = parent.frame()) {
  incore_base(base_sintetica())
  withr::defer(incore_base("inicial"), envir = env)
}

# Dibuja el gráfico completo para detectar errores que solo aparecen al pintar.
expect_dibuja <- function(grafico) {
  archivo <- withr::local_tempfile(fileext = ".pdf")
  grDevices::pdf(archivo)
  on.exit(grDevices::dev.off())
  expect_no_error(suppressWarnings(suppressMessages(print(grafico))))
}

datos_de <- function(tabla, region, columna) {
  tabla[[columna]][tabla$region == region]
}
