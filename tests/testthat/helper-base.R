# Base sintética con la estructura del Excel del IPE. No contiene datos reales.
#
# El valor original de cada indicador es 100 veces su puntaje. Así, una función
# que mezcle ambos devuelve un número reconocible.
#
# Con una semilla, los puntajes son aleatorios y un indicador (EDU3) empieza en la
# segunda edición, como los que el INCORE fue incorporando.
base_sintetica <- function(ediciones = 2020:2025, semilla = NULL) {
  regiones <- catalogo_region()
  regiones <- regiones[regiones$codigo != "PER", ]
  indicadores <- catalogo_indicadores()

  filas <- expand.grid(r = seq_len(nrow(regiones)),
                       i = seq_len(nrow(indicadores)),
                       edicion = ediciones)
  if (!is.null(semilla)) {
    nuevo <- indicadores$codigo[filas$i] == "EDU3" & filas$edicion == min(ediciones)
    filas <- filas[!nuevo, ]
  }
  puntaje <- 1 + ((filas$r * 7 + filas$i * 3 + filas$edicion) %% 80) / 10
  if (!is.null(semilla)) {
    puntaje <- withr::with_seed(semilla, stats::runif(nrow(filas), 0.5, 9.5))
  }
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

  # El puntaje de cada pilar es el promedio de sus indicadores y el puntaje
  # general es el promedio de los pilares, como en el INCORE.
  pilares <- catalogo_pilar()$nombre[-1]
  llave <- paste(comunes$Edición, comunes$Región)
  por_pilar <- do.call(rbind, lapply(pilares, function(p) {
    df <- comunes[general, ]
    df$Pilar <- p
    propios <- comunes$Pilar == p
    medias <- tapply(comunes$Valor[propios], llave[propios], mean)
    df$Valor <- as.numeric(medias[paste(df$Edición, df$Región)])
    df
  }))
  medias <- tapply(por_pilar$Valor, paste(por_pilar$Edición, por_pilar$Región),
                   mean)
  comunes$Valor[general] <- as.numeric(medias[llave[general]])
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
