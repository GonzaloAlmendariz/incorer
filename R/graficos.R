# Construcción de los gráficos --------------------------------------------------
# Las familias general_, indc_ y valor_ preparan los datos y comparten estas
# funciones, de modo que un mismo tipo de gráfico se ve igual en todas.

.un_valor <- function(df) {
  dplyr::filter(df, !is.na(.data$valor))
}

.sin_dato <- function(df) {
  faltan <- setdiff(unique(df$region), unique(df$region[!is.na(df$valor)]))
  if (length(faltan)) {
    message("Sin dato en la base: ", paste(faltan, collapse = ", "), ".")
  }
}

.resaltadas <- function(resaltar, regiones, usar_codigos = TRUE) {
  if (is.null(resaltar) || !length(resaltar)) return(character(0))
  elegidas <- .resolver_regiones(resaltar, usar_codigos)
  ausentes <- setdiff(elegidas, regiones)
  if (length(ausentes) == length(elegidas)) {
    stop("Ninguna región de `resaltar` está en el gráfico.", call. = FALSE)
  }
  intersect(elegidas, regiones)
}

# Regiones de mayor a menor promedio.
.orden_por_promedio <- function(df) {
  medias <- df |>
    dplyr::summarise(valor = mean(.data$valor), .by = "region") |>
    dplyr::arrange(dplyr::desc(.data$valor), .data$region)
  as.character(medias$region)
}

# Al resaltar, los demás datos quedan atenuados y los elegidos, en negrita.
.opacidad <- function(frente) ifelse(frente, 1, 0.3)
.letra_resaltada <- function(regiones, resaltadas) {
  ifelse(regiones %in% resaltadas, "bold", "plain")
}

# Color de cada región. Con la paleta "incorer" el color solo distingue las
# regiones resaltadas. Las otras paletas asignan un color a cada una.
.color_region <- function(regiones, paleta, resaltadas = character(0)) {
  regiones <- as.character(regiones)
  if (length(resaltadas)) {
    colores <- rep(.color[["tenue"]], length(regiones))
    names(colores) <- regiones
    orden <- c("magenta", "azul", "ocre", "verde", "petroleo", "lila",
               "terracota")
    propios <- if (length(resaltadas) <= 7) {
      unname(.color[orden[seq_along(resaltadas)]])
    } else {
      rep(.color[["magenta"]], length(resaltadas))
    }
    colores[resaltadas] <- propios
  } else if (paleta == "incorer") {
    colores <- rep(.color[["azul"]], length(regiones))
    names(colores) <- regiones
  } else {
    colores <- .colores_discretos(length(regiones), paleta)
    names(colores) <- regiones
  }
  if ("Perú" %in% regiones && !"Perú" %in% resaltadas) {
    colores[["Perú"]] <- .color[["tinta"]]
  }
  colores
}

# Un color por región en las series y los radares. Sigue el orden en que se pidieron las
# regiones, así que una región tiene el mismo color en los dos gráficos y en IncoreR Web.
.colores_series <- function(regiones, paleta, pedidas = NULL, usar_codigos = TRUE) {
  orden <- regiones
  # Con "ALL" o "AUTO3" no hay un orden pedido.
  if (!is.null(pedidas) && !any(pedidas %in% c("ALL", "AUTO3"))) {
    pedidas <- resolver_regiones_grupos(pedidas, usar_codigos)
    orden   <- union(intersect(pedidas, regiones), regiones)
  }
  colores <- .colores_discretos(length(orden), paleta)
  if (paleta == "incorer" && length(orden) > 1) colores[1:2] <- colores[2:1]
  stats::setNames(colores, orden)[regiones]
}

# Tramo del eje del puntaje que contiene los datos, en números enteros. Se usa en
# los gráficos de puntos y líneas. Las barras empiezan siempre en 0.
.limites_puntaje <- function(x, aire = 0) {
  rango <- range(x, na.rm = TRUE) + c(-aire, aire)
  c(max(0, floor(rango[1])), min(10, ceiling(rango[2])))
}

.marcas_puntaje <- function(limites) {
  salto <- if (diff(limites) > 6) 2 else 1
  seq(ceiling(limites[1] / salto) * salto, limites[2], salto)
}

# Un panel por indicador, con su escala. El nombre va en el rótulo del panel y la
# unidad debajo, con letra corriente. El rótulo reserva las líneas de la unidad, de
# modo que el texto queda fuera del área de los datos.
.paneles_libres <- function(df, columnas = 2L) {
  unidades <- df |>
    dplyr::distinct(.data$panel, .data$unidad_txt) |>
    dplyr::arrange(.data$panel)
  lineas <- stringr::str_count(unidades$unidad_txt, "\n") + 1
  # Los paneles de una misma fila reservan el mismo espacio.
  fila <- ceiling(seq_along(lineas) / columnas)
  reserva <- stats::ave(lineas, fila, FUN = max)
  unidades$reserva <- reserva
  unidades$texto <- paste0(unidades$unidad_txt, strrep("\n", reserva - lineas))
  rotulo <- stats::setNames(
    paste0(unidades$panel, strrep("\n", reserva)), unidades$panel
  )
  list(
    .g_texto_panel(data = unidades, inherit.aes = FALSE,
                   ggplot2::aes(-Inf, Inf, label = .data$texto,
                                vjust = -0.45 / .data$reserva), hjust = 0,
                   size = 3.1, lineheight = 1.05,
                   colour = .color[["tinta2"]]),
    ggplot2::facet_wrap(~panel, scales = "free", ncol = columnas,
                        labeller = ggplot2::as_labeller(rotulo)),
    ggplot2::coord_cartesian(clip = "off"),
    ggplot2::scale_x_continuous(labels = .marca_eje),
    ggplot2::scale_y_discrete(labels = NULL,
                              expand = ggplot2::expansion(add = 0.45)),
    tema_incore(),
    ggplot2::theme(panel.spacing.y = ggplot2::unit(6, "pt"),
                   strip.text = ggplot2::element_text(
                     margin = ggplot2::margin(4, 0, 5, 0)
                   ))
  )
}
