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
.promedio <- function(df, nacional, tipo, edicion, pilar, indicador) {
  todas    <- .datos(tipo, edicion, pilar, indicador)
  completo <- setequal(todas$region, df$region)
  usadas   <- if (isTRUE(nacional) || completo) todas else df
  list(
    valor = mean(usadas$valor, na.rm = TRUE),
    texto = paste0("Promedio de las ", sum(!is.na(usadas$valor)), " regiones",
                   if (!isTRUE(nacional) && !completo) " seleccionadas")
  )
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

.eje_puntaje <- "Puntaje (0 a 10)"

# Forma y color de la marca del promedio, o nada si no se pide.
.marca_promedio <- function(mostrar, shape, size, color, fill) {
  if (!isTRUE(mostrar)) return(NULL)
  list(shape = shape, size = size, color = color, fill = fill)
}

# Datos de un radar. Con "AUTO3" se eligen tres regiones según su promedio.
.datos_radar <- function(edicion, pilar, indicador, regiones, usar_codigos) {
  auto <- is.null(regiones) || identical(regiones, "AUTO3")
  df <- .datos(
    tipo         = "puntaje",
    ediciones    = edicion,
    pilar        = pilar,
    indicador    = indicador,
    regiones     = if (auto) "ALL" else regiones,
    usar_codigos = usar_codigos
  )
  if (!auto) return(df)
  elegidas <- .auto3(.un_valor(df))
  df |>
    dplyr::filter(.data$region %in% elegidas) |>
    dplyr::arrange(match(.data$region, elegidas))
}
