# Minúscula inicial, salvo en siglas como "PBI".
.minuscula <- function(x) {
  sigla <- grepl("^[A-ZÁÉÍÓÚÑ]{2,}", x)
  ifelse(sigla, x, paste0(tolower(substr(x, 1, 1)), substring(x, 2)))
}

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
      paste0("S/\u00a0", formatC(x, format = "f", digits = 0, big.mark = ",")),
    tipo == "soles" ~ paste0("S/\u00a0", dos),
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

# Decimales que hacen falta para que las marcas de un eje se lean sin redondeo, por
# ejemplo tres para 0.025.
.decimales_eje <- function(x, minimo = 2, maximo = 5) {
  x <- x[is.finite(x)]
  for (d in minimo:maximo) if (all(abs(x - round(x, d)) < 1e-9)) return(d)
  maximo
}

.con_signo <- function(x, decimales = 2) {
  texto <- sprintf(paste0("%+.", decimales, "f"), x)
  sub("-", "\u2212", sub("^[+-](0(\\.0+)?)$", "\\1", texto), fixed = TRUE)
}

.enumerar <- function(x) {
  if (length(x) < 2) return(paste(x, collapse = ""))
  # "e" ante el sonido "i", salvo en un diptongo ("y hielo").
  ultimo <- x[length(x)]
  nexo <- if (grepl("^h?[i\u00ed](?!e)", ultimo, ignore.case = TRUE, perl = TRUE)) "e" else "y"
  paste(paste(x[-length(x)], collapse = ", "), nexo, ultimo)
}
