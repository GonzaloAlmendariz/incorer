# Texto alternativo de los gráficos ----------------------------------------------------
#
# Quarto y R Markdown lo usan en las páginas web cuando el bloque no tiene `fig.alt`, y es
# lo que lee un lector de pantalla. Se calcula al pedirlo, así que incluye los cambios de
# título que se hagan después.

# Desde ggplot2 4.0 el texto puede ser una función del gráfico. En las versiones anteriores
# se registra al cargar el paquete un método de get_alt_text().

.ggplot2_4 <- function() utils::packageVersion("ggplot2") >= "4.0.0"

.get_alt_text_incore <- function(p, ...) {
  propio <- p$labels[["alt"]]
  if (is.null(propio)) .texto_alternativo(p) else propio
}

.tipos_grafico <- c(
  GeomSf = "Mapa", GeomDensityRidges = "Distribuciones", GeomBoxplot = "Cajas",
  GeomViolin = "Densidades", GeomTile = "Mapa de calor", GeomRaster = "Mapa de calor",
  GeomCol = "Barras", GeomBar = "Barras", GeomPolygon = "Radar", GeomPath = "Series",
  GeomLine = "Series", GeomSegment = "Segmentos", GeomPoint = "Puntos"
)

.texto_alternativo <- function(plot) {
  # Al construir el gráfico, ggplot2 llama a esta función con un texto.
  if (!inherits(plot, "ggplot")) return(plot)
  capas  <- unlist(lapply(plot$layers, function(x) class(x$geom)))
  tipo   <- .tipos_grafico[names(.tipos_grafico) %in% capas][1]
  partes <- c(plot$labels$title, plot$labels$subtitle)
  partes <- stringr::str_squish(gsub("\n", " ", as.character(partes)))
  titulo <- paste(partes[nzchar(partes)], collapse = ". ")
  textos <- c(paste0(if (is.na(tipo)) "Gráfico" else tipo, if (nzchar(titulo)) ": ", titulo),
              .texto_extremos(plot$data))
  paste0(sub("\\.$", "", textos), ".", collapse = " ")
}

# Región con el dato más alto y más bajo, si el gráfico tiene un dato por región.
.texto_extremos <- function(df) {
  if (!is.data.frame(df) || !all(c("region", "valor") %in% names(df))) return(NULL)
  region <- as.character(df$region)
  valor  <- df$valor
  usar   <- !is.na(valor) & region != "Perú"
  if (!is.numeric(valor) || sum(usar) < 2 || anyDuplicated(region)) return(NULL)
  region <- region[usar]
  valor  <- valor[usar]
  uno <- function(i) paste0(region[i], " (", .formato_alternativo(valor[i]), ")")
  paste0("Dato más alto: ", uno(which.max(valor)), ". Dato más bajo: ",
         uno(which.min(valor)))
}

.formato_alternativo <- function(x) {
  format(round(x, if (abs(x) >= 100) 0 else 2), big.mark = ",", trim = TRUE)
}
