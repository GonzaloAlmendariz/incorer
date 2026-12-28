# Los mismos colores de IncoreR Web (inst/explorador/explorador.css).
.color <- c(
  azul     = "#7486EE",  # color principal
  magenta  = "#A0134F",  # dato que se destaca
  ocre     = "#B87A14",
  verde    = "#4FA070",
  petroleo = "#0B5E90",
  lila     = "#9A6BB0",
  terracota = "#C8684A",
  gris     = "#958B90",  # puntos de contexto
  tenue    = "#CFC6CA",  # líneas de contexto
  claro    = "#C9D1F9",  # áreas de contexto
  franja   = "#CFD6FC",
  oscuro   = "#3D4EB0",
  suave    = "#ECE7E9",  # cuadrícula
  tinta    = "#2B1420",  # textos y líneas de referencia
  tinta2   = "#5E4651",  # ejes y subtítulos
  tinta3   = "#745F69"   # notas
)

.paletas_discretas <- c("incorer", "ipe", "okabe_ito", "viridis")

.paletas_continuas <- c("incorer", "blues", "greens", "viridis", "cividis",
                        "magma", "divergente")

# Un color por región. La paleta "incorer" llega a siete colores distinguibles.
.colores_discretos <- function(n, paleta) {
  base <- switch(
    paleta,
    incorer = unname(.color[1:7]),
    ipe = c(
      "#355C7D", "#6C5B7B", "#C06C84", "#F67280", "#F8B195", "#4575B4",
      "#74ADD1", "#ABD9E9", "#E0F3F8", "#FEE090", "#FDAE61", "#F46D43",
      "#D73027", "#66BD63", "#1A9850", "#006837", "#8C510A", "#BF812D",
      "#DFC27D", "#80CDC1", "#018571", "#35978F", "#A6CEE3", "#1F78B4",
      "#B2DF8A", "#33A02C"
    ),
    okabe_ito = c("#000000", "#E69F00", "#56B4E9", "#009E73", "#F0E442",
                  "#0072B2", "#D55E00", "#CC79A7"),
    viridis = NULL
  )
  if (is.null(base)) {
    return(grDevices::colorRampPalette(
      c("#440154", "#3B528B", "#21918C", "#5DC863", "#FDE725")
    )(n))
  }
  if (n <= length(base)) base[seq_len(n)] else grDevices::colorRampPalette(base)(n)
}

.colores_continuos <- function(paleta) {
  switch(
    paleta,
    incorer = c("#E4E8FC", "#A9B5F5", "#7486EE", "#3D4EB0", "#1F2560"),
    blues = c("#F7FBFF", "#DEEBF7", "#C6DBEF", "#9ECAE1", "#6BAED6", "#3182BD",
              "#08519C"),
    greens = c("#F7FCF5", "#E5F5E0", "#C7E9C0", "#A1D99B", "#74C476", "#31A354",
               "#006D2C"),
    viridis = c("#440154", "#3B528B", "#21918C", "#5DC863", "#FDE725"),
    cividis = c("#00204D", "#31446B", "#7C7B78", "#BBAE6F", "#FFEA46"),
    magma = c("#000004", "#3B0F70", "#8C2981", "#DE4968", "#FCA636", "#FCFDBF"),
    divergente = c("#A0134F", "#D7A1B6", "#F0ECEE", "#9CBFD3", "#0B5E90")
  )
}

# Posición de cada tono en la escala. Casi todos los puntajes generales están
# entre 3 y 8: ahí se concentra el cambio de color, sin mover los límites 0 y 10.
.posicion_tonos <- function(paleta, limites) {
  if (paleta == "incorer" && identical(limites, c(0, 10))) {
    c(0, 0.35, 0.5, 0.65, 1)
  } else {
    NULL
  }
}

.escala_continua <- function(paleta, limites, titulo) {
  ggplot2::scale_fill_gradientn(
    colours = .colores_continuos(paleta), limits = limites, name = titulo,
    values = .posicion_tonos(paleta, limites),
    na.value = "#EDE8EA",
    breaks = if (identical(limites, c(0, 10))) seq(0, 10, 2) else ggplot2::waiver(),
    labels = .marca_eje,
    guide = ggplot2::guide_colourbar(
      theme = ggplot2::theme(
        legend.key.width = ggplot2::unit(120, "pt"),
        legend.key.height = ggplot2::unit(8, "pt"),
        legend.title.position = "top"
      )
    )
  )
}

# Texto claro u oscuro según la luminosidad del color de fondo.
.texto_sobre <- function(valor, paleta, limites) {
  fondo <- scales::gradient_n_pal(
    .colores_continuos(paleta), .posicion_tonos(paleta, limites)
  )(scales::rescale(valor, from = limites))
  fondo[is.na(fondo)] <- "#FFFFFF"
  .tinta_sobre(fondo)
}

# Tinta con más contraste sobre cada fondo, según su luminancia relativa.
.tinta_sobre <- function(fondo) {
  x <- grDevices::col2rgb(fondo) / 255
  lineal <- ifelse(x <= 0.04045, x / 12.92, ((x + 0.055) / 1.055)^2.4)
  luz <- colSums(lineal * c(0.2126, 0.7152, 0.0722))
  ifelse(luz > 0.2, .color[["tinta"]], "#FFFFFF")
}

.limites_valor <- function(x) {
  limites <- range(x, na.rm = TRUE)
  if (diff(limites) == 0) limites + c(-0.5, 0.5) else limites
}
