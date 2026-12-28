.pilares <- c("ECO", "LAB", "INF", "SAL", "EDU", "INS")

# Título y subtítulo del puntaje general o de un pilar.
.titulo_general <- function(pilar, edicion) {
  if (is.null(pilar) || pilar == "GEN") {
    list(titulo = "Índice de Competitividad Regional",
         subtitulo = paste0("Puntaje general, INCORE ", edicion))
  } else {
    list(titulo = .nombre_pilar(pilar),
         subtitulo = paste0("Puntaje del pilar, INCORE ", edicion))
  }
}

# Promedio simple de las regiones, con el nombre de lo que promedia.
.promedio <- function(df, nacional, edicion, pilar, indicador) {
  todas <- .datos("puntaje", edicion, pilar, indicador)
  completo <- setequal(todas$region, df$region)
  if (isTRUE(nacional) || completo) {
    list(valor = mean(todas$valor, na.rm = TRUE),
         texto = paste("Promedio de las", sum(!is.na(todas$valor)), "regiones"))
  } else {
    list(valor = mean(df$valor, na.rm = TRUE),
         texto = paste("Promedio de las", sum(!is.na(df$valor)),
                       "regiones seleccionadas"))
  }
}

.elegir_pilares <- function(pilares, usar_codigos) {
  if (is.null(pilares) || identical(pilares, "ALL")) return(.pilares)
  elegidos <- intersect(.pilares, .codigo_pilar(pilares, usar_codigos))
  if (!length(elegidos)) {
    stop("`pilares` debe incluir al menos uno de los seis pilares.",
         call. = FALSE)
  }
  elegidos
}
