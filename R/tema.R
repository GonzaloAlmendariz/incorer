# Colores y tema --------------------------------------------------------------

.color <- c(
  azul     = "#7486EE",  # color principal
  magenta  = "#A0134F",  # dato que se destaca
  ocre     = "#D99A2B",
  verde    = "#4FA070",
  petroleo = "#0B5E90",
  lila     = "#9A6BB0",
  terracota = "#C8684A",
  gris     = "#BDB4B8",  # datos de contexto
  suave    = "#ECE7E9",  # cuadrícula
  tinta    = "#331723"   # textos y líneas de referencia
)

#' Tema de los gráficos del paquete
#'
#' Tema de ggplot2 que usan todos los gráficos de incorer. Se puede agregar a
#' otros gráficos o usar como base para ajustar los del paquete.
#'
#' @param base_size Tamaño de letra, en puntos.
#' @param base_family Tipo de letra. Se puede fijar para toda la sesión con
#'   `options(incorer.letra = "Inter")`.
#' @return Un tema de ggplot2.
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) + geom_point() + tema_incore()
#' @export
tema_incore <- function(base_size = 12,
                        base_family = getOption("incorer.letra", "")) {
  tinta <- .color[["tinta"]]
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = tinta),
      axis.text = ggplot2::element_text(colour = tinta,
                                        size = ggplot2::rel(0.85)),
      axis.title = ggplot2::element_text(size = ggplot2::rel(0.9)),
      plot.title = ggplot2::element_text(face = "bold",
                                         size = ggplot2::rel(1.25)),
      plot.subtitle = ggplot2::element_text(
        margin = ggplot2::margin(b = 10)
      ),
      plot.title.position = "plot",
      plot.caption = ggplot2::element_text(
        size = ggplot2::rel(0.75), hjust = 0,
        margin = ggplot2::margin(t = 10)
      ),
      plot.caption.position = "plot",
      plot.margin = ggplot2::margin(12, 16, 10, 12),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = .color[["suave"]],
                                               linewidth = 0.4),
      panel.spacing.x = ggplot2::unit(24, "pt"),
      panel.spacing.y = ggplot2::unit(14, "pt"),
      strip.clip = "off",
      strip.text = ggplot2::element_text(face = "bold", hjust = 0,
                                         size = ggplot2::rel(0.85)),
      legend.position = "top",
      legend.justification = "left",
      legend.title = ggplot2::element_text(size = ggplot2::rel(0.85)),
      legend.text = ggplot2::element_text(size = ggplot2::rel(0.85)),
      legend.key.size = ggplot2::unit(12, "pt")
    )
}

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
    incorer = c("#F3F4FD", "#D5DBFA", "#A9B5F5", "#7486EE", "#3D4EB0",
                "#1F2560"),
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

.escala_continua <- function(paleta, limites, titulo) {
  ggplot2::scale_fill_gradientn(
    colours = .colores_continuos(paleta), limits = limites, name = titulo,
    na.value = "#E9E5E7",
    breaks = if (identical(limites, c(0, 10))) seq(0, 10, 2) else ggplot2::waiver(),
    guide = ggplot2::guide_colourbar(
      theme = ggplot2::theme(
        legend.key.width = ggplot2::unit(110, "pt"),
        legend.key.height = ggplot2::unit(8, "pt"),
        legend.title.position = "top"
      )
    )
  )
}

# Texto claro u oscuro según la luminosidad del color de fondo.
.texto_sobre <- function(valor, paleta, limites) {
  fondo <- scales::gradient_n_pal(.colores_continuos(paleta))(
    scales::rescale(valor, from = limites)
  )
  fondo[is.na(fondo)] <- "#FFFFFF"
  luz <- colSums(grDevices::col2rgb(fondo) * c(0.299, 0.587, 0.114))
  ifelse(luz > 140, .color[["tinta"]], "#FFFFFF")
}

.limites_valor <- function(x) {
  limites <- range(x, na.rm = TRUE)
  if (diff(limites) == 0) limites + c(-0.5, 0.5) else limites
}

# Títulos y notas ---------------------------------------------------------------

.cortar <- function(x, ancho = 85) {
  # El espacio duro evita que el año de la edición quede solo en una línea.
  x <- gsub("INCORE (\\d{4})", "INCORE\u00a0\\1", x)
  stringr::str_wrap(x, ancho)
}

.con_edicion <- function(ediciones) {
  if (length(ediciones) == 1) {
    paste("INCORE", ediciones)
  } else {
    paste("ediciones", min(ediciones), "a", max(ediciones))
  }
}

.fuente_ipe <- "Fuente: INCORE, Instituto Peruano de Economía (IPE)."

# Fuente original de cada indicador y año al que corresponde el dato.
.nota_fuente <- function(df, tipo = "valor") {
  if (tipo == "puntaje") return(.fuente_ipe)
  fuentes <- unique(sub("\\.$", "", df$fuente[!is.na(df$fuente)]))
  nota <- if (!length(fuentes)) {
    .fuente_ipe
  } else {
    fuentes <- unique(trimws(sub("\\.?\\s*Cálculos IPE$", "", fuentes)))
    paste0(if (length(fuentes) > 1) "Fuentes: " else "Fuente: ",
           paste(fuentes, collapse = "; "), ". Cálculos del IPE.")
  }
  anios <- sort(unique(df$anio[!is.na(df$anio) & !is.na(df$valor)]))
  if (length(unique(df$edicion)) == 1 && length(anios)) {
    nota <- paste0(nota, " Año del dato: ", paste(anios, collapse = " y "), ".")
  }
  .cortar(nota, 110)
}

# Unidades --------------------------------------------------------------------

.tipo_unidad <- function(unidad) {
  u <- .simplificar(unidad)
  dplyr::case_when(
    is.na(unidad) ~ "otro",
    u == .simplificar(.puntaje) ~ "puntaje",
    grepl("puntos porcentuales", u) ~ "puntos",
    grepl("porcentaje", u) ~ "porcentaje",
    grepl("logaritmos", u) ~ "logaritmo",
    grepl("^centavos", u) ~ "centavos",
    grepl("^soles", u) ~ "soles",
    grepl("^horas", u) ~ "horas",
    TRUE ~ "numero"
  )
}

.unidad_corta <- function(unidad) {
  corta <- c(puntaje = "Puntaje (0 a 10)", puntos = "Puntos porcentuales",
             porcentaje = "Porcentaje", logaritmo = "Logaritmo del PBI real",
             centavos = "Centavos de sol por kWh", soles = "Soles",
             horas = "Horas al día")
  salida <- unname(corta[.tipo_unidad(unidad)])
  # Las demás unidades se nombran con la descripción de la base.
  ifelse(is.na(salida), as.character(unidad), salida)
}

.formato_valor <- function(x, unidad) {
  tipo <- rep_len(.tipo_unidad(unidad), length(x))
  uno <- formatC(x, format = "f", digits = 1, big.mark = ",")
  dos <- formatC(x, format = "f", digits = 2, big.mark = ",")
  salida <- dplyr::case_when(
    tipo == "porcentaje" ~ paste0(uno, "%"),
    tipo %in% c("puntos", "centavos") ~ uno,
    tipo == "soles" & abs(x) >= 100 ~
      paste("S/", formatC(x, format = "f", digits = 0, big.mark = ",")),
    tipo == "soles" ~ paste("S/", dos),
    tipo == "horas" ~ paste(uno, "h"),
    TRUE ~ dos
  )
  ifelse(is.na(x), "s. d.", trimws(salida))
}

# Paquetes que solo usan algunas funciones ----------------------------------------

.requiere <- function(paquete, para) {
  if (!requireNamespace(paquete, quietly = TRUE)) {
    stop("Se necesita el paquete ", paquete, " para ", para,
         ". Se instala con install.packages(\"", paquete, "\").", call. = FALSE)
  }
}
