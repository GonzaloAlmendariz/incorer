# Colores, letras y tema -------------------------------------------------------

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

.letra <- function() getOption("incorer.letra", "")
.letra_titulo <- function() getOption("incorer.letra_titulo", .letra())

# Rótulos dentro del gráfico, con la misma letra que el tema.
.g_texto <- function(..., family = .letra()) {
  ggplot2::geom_text(..., family = family)
}
.g_repel <- function(..., family = .letra()) {
  ggrepel::geom_text_repel(..., family = family)
}

#' Letras de los gráficos
#'
#' Los gráficos usan la letra del sistema, que está disponible en cualquier
#' equipo. `letras_incore()` activa hasta cerrar la sesión las letras de IncoreR
#' Web, Inter y Literata, que vienen con el paquete y no hay que instalar.
#'
#' Las letras se ven en los dispositivos gráficos del paquete ragg.
#' [ggplot2::ggsave()] lo usa para los archivos PNG si está instalado. En RStudio
#' se elige en las opciones globales, en "General", "Graphics", con el valor AGG.
#' En un documento de Quarto o R Markdown se indica con `dev = "ragg_png"`. El
#' dispositivo [grDevices::pdf()] no las admite.
#'
#' @param activar Con `FALSE` se vuelve a la letra del sistema.
#' @return `TRUE` si las letras quedan activas, de forma invisible.
#' @examples
#' \dontrun{
#' letras_incore()
#' grafico <- general_barras(2025)
#' ggplot2::ggsave("puntajes.png", grafico, width = 8, height = 6)
#' letras_incore(FALSE)
#' }
#' @export
letras_incore <- function(activar = TRUE) {
  if (!isTRUE(activar)) {
    options(incorer.letra = NULL, incorer.letra_titulo = NULL)
    return(invisible(FALSE))
  }
  .requiere("systemfonts", "usar las letras del paquete")
  .requiere("ragg", "dibujar con las letras del paquete")
  letras <- c(texto = "Inter incorer", titulo = "Literata incorer")
  # Una letra solo se puede registrar una vez por sesión.
  faltan <- !letras %in% systemfonts::registry_fonts()$family
  archivo <- function(x) system.file("letras", x, package = "incorer")
  if (faltan[1]) {
    systemfonts::register_font(letras[["texto"]],
                               plain = archivo("Inter-Regular.ttf"),
                               bold = archivo("Inter-SemiBold.ttf"))
  }
  if (faltan[2]) {
    systemfonts::register_font(letras[["titulo"]],
                               plain = archivo("Literata-SemiBold.ttf"),
                               bold = archivo("Literata-SemiBold.ttf"))
  }
  options(incorer.letra = letras[["texto"]],
          incorer.letra_titulo = letras[["titulo"]])
  invisible(TRUE)
}

#' Tema de los gráficos del paquete
#'
#' Tema de ggplot2 que usan todos los gráficos de incorer. Se puede agregar a
#' otros gráficos o usar como base para ajustar los del paquete.
#'
#' @param base_size Tamaño de letra, en puntos.
#' @param base_family Tipo de letra. Se puede fijar para toda la sesión con
#'   `options(incorer.letra = "Inter")` o activar las del paquete con
#'   [letras_incore()].
#' @param titulo_family Tipo de letra del título.
#' @return Un tema de ggplot2.
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) + geom_point() + tema_incore()
#' @export
tema_incore <- function(base_size = 12,
                        base_family = getOption("incorer.letra", ""),
                        titulo_family = getOption("incorer.letra_titulo",
                                                  base_family)) {
  tinta <- .color[["tinta"]]
  tinta2 <- .color[["tinta2"]]
  tema <- ggplot2::theme_minimal(base_size = base_size,
                                 base_family = base_family) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = tinta),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA),
      axis.text = ggplot2::element_text(colour = tinta,
                                        size = ggplot2::rel(0.85)),
      axis.title = ggplot2::element_text(colour = tinta2,
                                         size = ggplot2::rel(0.85)),
      axis.title.x = ggplot2::element_text(
        margin = ggplot2::margin(t = 6)
      ),
      plot.title = ggplot2::element_text(family = titulo_family, face = "bold",
                                         size = ggplot2::rel(1.5),
                                         margin = ggplot2::margin(b = 5)),
      plot.subtitle = ggplot2::element_text(
        colour = tinta2, lineheight = 1.15, margin = ggplot2::margin(b = 12)
      ),
      plot.title.position = "plot",
      plot.caption = ggplot2::element_text(
        colour = .color[["tinta2"]], size = ggplot2::rel(0.8), hjust = 0,
        lineheight = 1.2, margin = ggplot2::margin(t = 12)
      ),
      plot.caption.position = "plot",
      plot.margin = ggplot2::margin(16, 18, 12, 16),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = .color[["suave"]],
                                               linewidth = 0.35),
      panel.spacing.x = ggplot2::unit(24, "pt"),
      panel.spacing.y = ggplot2::unit(16, "pt"),
      strip.clip = "off",
      strip.text = ggplot2::element_text(face = "bold", hjust = 0, vjust = 0,
                                         size = ggplot2::rel(0.88),
                                         margin = ggplot2::margin(4, 0, 6, 0)),
      legend.position = "top",
      legend.justification = "left",
      # La leyenda empieza donde empieza el título.
      legend.location = "plot",
      legend.margin = ggplot2::margin(0, 0, 4, 0),
      legend.title = ggplot2::element_text(colour = tinta2,
                                           size = ggplot2::rel(0.8)),
      legend.text = ggplot2::element_text(size = ggplot2::rel(0.88)),
      legend.key.size = ggplot2::unit(12, "pt"),
      legend.key.spacing.x = ggplot2::unit(12, "pt")
    )
  class(tema) <- c("incore_tema", class(tema))
  tema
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

# Títulos y notas ---------------------------------------------------------------

.cortar <- function(x, ancho = 82) {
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

# La fuente es la base en uso, que se identifica por su edición más reciente.
.fuente_ipe <- function() citar_incore(formato = "nota")

# Fuente, instituciones que producen el dato y año al que corresponde.
.nota_fuente <- function(df, tipo = "valor") {
  if (tipo == "puntaje") return(.fuente_ipe())
  fuentes <- unique(sub("\\.$", "", df$fuente[!is.na(df$fuente)]))
  fuentes <- sub("\\.?\\s*C[aá]l?culos IPE$", "", fuentes)
  # Un indicador puede tener varias fuentes, separadas por un punto y coma o un punto.
  fuentes <- unique(trimws(unlist(strsplit(fuentes, ";|\\. "))))
  nota <- .fuente_ipe()
  if (length(fuentes)) {
    nota <- paste0(sub("\\.$", "", nota), ", con datos de ",
                   paste(fuentes, collapse = "; "), ".")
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
    grepl("porcentaje|resueltos del total", u) ~ "porcentaje",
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

# Números de los ejes, con el mismo separador de miles que los datos.
.marca_eje <- function(x) {
  texto <- format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  texto[is.na(x)] <- NA
  texto
}

# Paquetes que solo usan algunas funciones ----------------------------------------

.requiere <- function(paquete, para) {
  if (!requireNamespace(paquete, quietly = TRUE)) {
    stop("Se necesita el paquete ", paquete, " para ", para,
         ". Se instala con install.packages(\"", paquete, "\").", call. = FALSE)
  }
}

# Decimales que hacen falta para que las marcas de un eje se lean sin redondeo, por
# ejemplo tres para 0.025.
.decimales_eje <- function(x, minimo = 2, maximo = 5) {
  x <- x[is.finite(x)]
  for (d in minimo:maximo) if (all(abs(x - round(x, d)) < 1e-9)) return(d)
  maximo
}
