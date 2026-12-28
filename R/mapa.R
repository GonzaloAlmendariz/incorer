# Mapas -------------------------------------------------------------------------

#' Mapa de las regiones del INCORE
#'
#' Límites de las 25 regiones que usa el índice, en formato `sf`. "Lima*" reúne
#' la provincia de Lima y el Callao. "Lima Provincias" es el resto del
#' departamento de Lima.
#'
#' @format Un objeto `sf` con 25 filas y las columnas `region` y `geometry`, en
#'   coordenadas WGS 84.
#' @source Natural Earth, límites departamentales a escala 1:10 millones,
#'   <https://www.naturalearthdata.com>. Son de dominio público. El script
#'   `data-raw/peru_mapa.R` del repositorio reúne las regiones.
"peru_mapa"

#' Descargar el mapa de las regiones
#'
#' Los gráficos usan [peru_mapa], que ya viene en el paquete y no necesita
#' descarga. Esta función construye un mapa con las mismas regiones a partir de los
#' límites de GADM, que tienen más detalle.
#'
#' GADM admite el uso académico y no comercial. Redistribuir sus límites o usarlos
#' con fines comerciales necesita su permiso (<https://gadm.org/license.html>).
#'
#' @param path Carpeta donde se guarda la descarga.
#' @param version Versión de GADM.
#' @param simplificar Tolerancia para simplificar los límites, en grados. Con 0
#'   no se simplifican.
#' @param refresh_cache Si es `TRUE`, vuelve a construir el mapa guardado.
#' @param nombre_lima_star Nombre de la región que reúne Lima y Callao.
#' @return Un objeto `sf` con las columnas `region` y `geometry`.
#' @examples
#' \dontrun{
#' general_mapa(2025, mapa_sf = mapa_peru())
#' }
#' @export
mapa_peru <- function(path = NULL,
                      version = "4.1",
                      simplificar = 0,
                      refresh_cache = FALSE,
                      nombre_lima_star = "Lima*") {
  .requiere("geodata", "descargar los límites de GADM")
  if (is.null(path)) path <- .carpeta_cache()
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
  archivo <- file.path(path, sprintf(
    "mapa_peru_gadm%s_s%g_%s.rds", version, simplificar,
    gsub("[^A-Za-z0-9]+", "_", nombre_lima_star)
  ))
  if (file.exists(archivo) && !isTRUE(refresh_cache)) return(readRDS(archivo))

  limites <- geodata::gadm("PER", level = 2, path = path, version = version)
  limites <- sf::st_as_sf(limites)
  dep <- .simplificar(limites$NAME_1)
  prov <- .simplificar(limites$NAME_2)
  dic <- catalogo_region()
  region <- dic$nombre[match(dep, .simplificar(dic$nombre))]
  region[dep == "lima"] <- "Lima Provincias"
  region[dep == "callao" | (dep == "lima" & prov == "lima")] <- nombre_lima_star
  # GADM 4.1 puede listar la provincia de Lima como un departamento aparte.
  region[dep == "lima province"] <- nombre_lima_star
  if (anyNA(region)) {
    stop("GADM contiene departamentos no previstos: ",
         paste(unique(limites$NAME_1[is.na(region)]), collapse = ", "), ".",
         call. = FALSE)
  }

  nombres <- sort(unique(region))
  geometria <- do.call(c, lapply(nombres, function(r) {
    sf::st_union(sf::st_geometry(limites)[region == r])
  }))
  mapa <- sf::st_sf(region = nombres, geometry = geometria)
  if (simplificar > 0) {
    mapa <- .simplificar_mapa(mapa, simplificar)
  }
  mapa <- sf::st_make_valid(mapa)
  saveRDS(mapa, archivo)
  mapa
}

# La tolerancia se expresa en grados, por eso se simplifica sobre el plano.
.simplificar_mapa <- function(mapa, tolerancia) {
  crs <- sf::st_crs(mapa)
  plano <- suppressWarnings(sf::st_set_crs(mapa, NA))
  plano <- sf::st_simplify(plano, dTolerance = tolerancia,
                           preserveTopology = TRUE)
  sf::st_set_crs(plano, crs)
}

.etiquetas_mapa <- c("region", "repel", "texto", "ninguna")

.g_mapa <- function(df, titulo, subtitulo, nota, paleta, limites, titulo_escala,
                    unidad, mapa_sf, simplificar, zoom, expand_zoom,
                    etiquetas) {
  mapa <- if (is.null(mapa_sf)) incorer::peru_mapa else mapa_sf
  if (inherits(mapa, "SpatVector")) mapa <- sf::st_as_sf(mapa)
  if (!inherits(mapa, "sf") || !"region" %in% names(mapa)) {
    stop("`mapa_sf` debe ser un objeto sf con la columna `region`.",
         call. = FALSE)
  }
  if (simplificar > 0) {
    mapa <- .simplificar_mapa(mapa, simplificar)
  }
  mapa$valor <- df$valor[match(mapa$region, df$region)]
  con_dato <- mapa[!is.na(mapa$valor), ]
  if (!nrow(con_dato)) {
    stop("Los nombres de `mapa_sf$region` no coinciden con los de la base.",
         call. = FALSE)
  }

  centros <- .centros(con_dato)
  rotulos <- data.frame(region = con_dato$region, valor = con_dato$valor,
                        x = centros[, 1], y = centros[, 2])
  rotulos$texto <- .formato_valor(rotulos$valor, unidad)
  marco <- sf::st_bbox(if (isTRUE(zoom)) con_dato else mapa)
  ancho <- marco[["xmax"]] - marco[["xmin"]]
  alto <- marco[["ymax"]] - marco[["ymin"]]
  zoom <- isTRUE(zoom)
  aire <- if (zoom) expand_zoom else 0.02
  limites_x <- marco[c("xmin", "xmax")] + c(-1, 1) * ancho * aire
  limites_y <- marco[c("ymin", "ymax")] + c(-1, 1) * alto * aire

  if (etiquetas == "region") {
    rotulos <- .lugar_rotulos(rotulos, con_dato, ancho, alto, zoom)
    # Espacio para los rótulos que quedan a la izquierda del mapa.
    if (!all(rotulos$dentro)) limites_x[1] <- limites_x[1] - 0.42 * ancho
  }
  if (!zoom) {
    # El mapa del país es angosto. El espacio libre se reparte a los lados, y la
    # escala de color va al norte de Tumbes, donde no hay regiones ni rótulos.
    falta <- 1.12 * diff(limites_y) - diff(limites_x)
    if (falta > 0) limites_x <- limites_x + c(-0.6, 0.4) * falta
  }

  p <- ggplot2::ggplot(mapa) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data$valor), colour = "white",
                     linewidth = 0.4) +
    .escala_continua(paleta, limites, titulo_escala)
  if (etiquetas != "ninguna") {
    tono <- .texto_sobre(rotulos$valor, paleta, limites)
    capa <- if (etiquetas == "region") {
      .capa_nombres(rotulos, con_dato, tono, ancho, alto)
    } else if (etiquetas == "texto") {
      .g_texto(
        data = rotulos, ggplot2::aes(.data$x, .data$y, label = .data$texto),
        size = 3.1, colour = tono
      )
    } else {
      # El borde mantiene legible el texto que queda fuera de su región.
      .g_repel(
        data = rotulos, ggplot2::aes(.data$x, .data$y, label = .data$texto),
        size = 3.1, seed = 1, box.padding = 0.12, point.size = NA,
        lineheight = 0.9, colour = .color[["tinta"]], bg.colour = "white",
        bg.r = 0.16, min.segment.length = 0.6, segment.colour = "#7D6B73",
        max.overlaps = Inf
      )
    }
    p <- p + capa
  }

  # Con un acercamiento, las regiones vecinas no deben salir del recuadro.
  p +
    ggplot2::coord_sf(xlim = limites_x, ylim = limites_y, datum = NA,
                      expand = FALSE, clip = if (zoom) "on" else "off") +
    ggplot2::labs(title = .cortar(titulo, 52), subtitle = .cortar(subtitulo, 75),
                  x = NULL, y = NULL,
                  caption = .cortar(gsub("\n", " ", nota), 85)) +
    tema_incore() +
    ggplot2::theme(panel.grid.major = ggplot2::element_blank()) +
    if (!zoom) {
      ggplot2::theme(
        legend.position = "inside",
        legend.position.inside = c(0, 1),
        legend.justification.inside = c(0, 1),
        legend.direction = "horizontal",
        legend.background = ggplot2::element_blank()
      )
    }
}

# Punto donde se escribe el rótulo: el centro del mayor círculo que entra en la
# región. Se calcula sobre el plano.
.centros <- function(mapa) {
  plano <- sf::st_set_crs(sf::st_geometry(mapa), NA)
  circulos <- tryCatch(sf::st_inscribed_circle(plano, 0.01),
                       error = function(e) NULL)
  # sf agrega una geometría vacía por cada círculo.
  if (!is.null(circulos)) circulos <- circulos[!sf::st_is_empty(circulos)]
  puntos <- if (length(circulos) == length(plano)) {
    sf::st_centroid(circulos)
  } else {
    # GEOS anterior a 3.9 no calcula el círculo.
    suppressWarnings(sf::st_point_on_surface(plano))
  }
  sf::st_coordinates(puntos)
}

.costa <- c("Tumbes", "Piura", "Lambayeque", "La Libertad", "Áncash", "Lima*",
            "Lima Provincias", "Ica", "Arequipa", "Moquegua", "Tacna")

# Decide qué rótulos van dentro de su región. Un rótulo va dentro si su caja entra
# completa en el polígono. La caja se estima con el tamaño del texto respecto al
# mapa. En el mapa del país, los de la costa van siempre sobre el mar.
.lugar_rotulos <- function(rotulos, mapa, ancho, alto, zoom) {
  escala <- max(alto, 0.7 * ancho)
  plano <- sf::st_set_crs(sf::st_geometry(mapa), NA)
  plano <- plano[match(rotulos$region, mapa$region)]
  rotulos$nombre <- stringr::str_wrap(rotulos$region, 9)
  rotulos$dentro <- FALSE
  centros <- rotulos[c("x", "y")]
  medios <- matrix(0, nrow(rotulos), 2)
  for (i in seq_len(nrow(rotulos))) {
    if (!zoom && rotulos$region[i] %in% .costa) next
    lineas <- c(strsplit(rotulos$nombre[i], "\n")[[1]], rotulos$texto[i])
    medio <- c(max(nchar(lineas)) * 0.0135, length(lineas) * 0.028) * escala / 2
    lugar <- .lugar_caja(plano[[i]], c(rotulos$x[i], rotulos$y[i]), medio)
    if (is.null(lugar)) next
    rotulos[i, c("x", "y")] <- as.list(lugar)
    rotulos$dentro[i] <- TRUE
    medios[i, ] <- medio
  }
  # Un rótulo por el que pasaría la línea de otra región también sale.
  repeat {
    cruzado <- vapply(seq_len(nrow(rotulos)), function(i) {
      rotulos$dentro[i] && any(
        !rotulos$dentro & rotulos$x > rotulos$x[i] - medios[i, 1] &
          abs(rotulos$y - rotulos$y[i]) < medios[i, 2] + 0.01 * alto
      )
    }, logical(1))
    if (!any(cruzado)) break
    rotulos$dentro[cruzado] <- FALSE
    rotulos[cruzado, c("x", "y")] <- centros[cruzado, ]
  }
  rotulos
}

# Punto más cercano al centro donde la caja entra en la región, o NULL.
.lugar_caja <- function(region, centro, medio) {
  marco <- sf::st_bbox(region)
  puntos <- expand.grid(
    x = c(centro[1], seq(marco[["xmin"]], marco[["xmax"]], length.out = 15)),
    y = c(centro[2], seq(marco[["ymin"]], marco[["ymax"]], length.out = 15))
  )
  puntos <- puntos[order((puntos$x - centro[1])^2 + (puntos$y - centro[2])^2), ]
  esquinas <- rbind(c(-1, -1), c(1, -1), c(1, 1), c(-1, 1), c(-1, -1))
  cajas <- sf::st_sfc(lapply(seq_len(nrow(puntos)), function(i) {
    sf::st_polygon(list(cbind(puntos$x[i] + esquinas[, 1] * medio[1],
                              puntos$y[i] + esquinas[, 2] * medio[2])))
  }))
  entra <- lengths(sf::st_covered_by(cajas, sf::st_sfc(region))) > 0
  if (!any(entra)) return(NULL)
  unlist(puntos[which(entra)[1], ], use.names = FALSE)
}

# Alturas con una separación mínima, lo más cerca posible de las originales. `y`
# va de mayor a menor.
.separar <- function(y, minimo) {
  paso <- seq_along(y) * minimo
  -stats::isoreg(-y - paso)$yf - paso
}

# Nombre y dato de cada región. Si no entran en ella, van a la izquierda del mapa
# con una línea hasta la región.
.capa_nombres <- function(rotulos, mapa, tono, ancho, alto) {
  capas <- list()

  dentro <- rotulos[rotulos$dentro, ]
  if (nrow(dentro)) {
    dentro$texto <- paste0(dentro$nombre, "\n", dentro$texto)
    capas <- c(capas, list(.g_texto_mapa(
      data = dentro, ggplot2::aes(.data$x, .data$y, label = .data$texto),
      size = 2.8, lineheight = 0.9, colour = tono[rotulos$dentro]
    )))
  }

  fuera <- rotulos[!rotulos$dentro, ]
  if (nrow(fuera)) {
    fuera <- fuera[order(-fuera$y), ]
    fuera$y_rotulo <- .separar(fuera$y, 0.036 * alto)
    # Cada rótulo termina donde empieza el mapa a su altura.
    borde <- sf::st_coordinates(mapa)
    fuera$x_rotulo <- vapply(fuera$y_rotulo, function(y) {
      cerca <- abs(borde[, "Y"] - y) < 0.025 * alto
      if (any(cerca)) min(borde[cerca, "X"]) else min(borde[, "X"])
    }, numeric(1)) - 0.03 * ancho
    fuera$texto <- paste(fuera$region, fuera$texto, sep = "  ")
    linea <- ggplot2::aes(.data$x_rotulo + 0.008 * ancho, .data$y_rotulo,
                          xend = .data$x, yend = .data$y)
    capas <- c(capas, list(
      # El borde blanco separa la línea de las regiones que cruza.
      ggplot2::geom_segment(data = fuera, linea, colour = "white",
                            linewidth = 1),
      ggplot2::geom_segment(data = fuera, linea, colour = .color[["tinta2"]],
                            linewidth = 0.3),
      ggplot2::geom_point(
        data = fuera, ggplot2::aes(.data$x, .data$y), size = 1.5,
        shape = 21, fill = "white", colour = .color[["tinta2"]], stroke = 0.4
      ),
      .g_texto_mapa(
        data = fuera, ggplot2::aes(.data$x_rotulo, .data$y_rotulo,
                                   label = .data$texto),
        size = 3.1, hjust = 1, colour = .color[["tinta"]]
      )
    ))
  }
  capas
}
