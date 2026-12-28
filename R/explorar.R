# Explorador interactivo -----------------------------------------------------------

#' IncoreR Web, la página para consultar el índice
#'
#' Genera IncoreR Web, una página para consultar el índice sin escribir código, y
#' la abre en el navegador. Parte de una pantalla de inicio y tiene
#' nueve secciones: panorama, región, comparación, matriz, relación entre
#' indicadores, brechas, simulador, ponderación y datos. Cada una muestra el código
#' de R que produce el mismo resultado con el paquete.
#'
#' La dirección terminada en `#/muestra` abre una vista breve, sin menú, para
#' insertarla en otra página con un `iframe`.
#'
#' La página es un solo archivo HTML con la base elegida con [incore_base()]
#' incluida. Funciona sin conexión y sin una sesión de R abierta, por lo que se
#' puede guardar o enviar. En RStudio también se abre desde el menú "Addins". El IPE prohíbe redistribuir su base con fines
#' comerciales sin autorización.
#'
#' @param archivo Ruta del archivo HTML. Con `NULL` se usa uno temporal, que se
#'   borra al cerrar la sesión.
#' @param abrir Si es `TRUE`, abre la página en el navegador.
#' @param region Región elegida al abrir la página, por código o nombre.
#' @param indicador Indicador o pilar elegido al abrir la página.
#' @param edicion Edición elegida al abrir la página. Con `NULL` es la más
#'   reciente.
#' @param pantalla Pantalla inicial: `"inicio"`, `"panorama"`, `"region"`,
#'   `"comparacion"`, `"matriz"`, `"relacion"`, `"brechas"`,
#'   `"simulador"`, `"ponderacion"`, `"datos"` o `"acerca"`. Con `NULL` es "panorama" si se indica un indicador, "region" si
#'   se indica solo una región e "inicio" en los demás casos.
#' @return La ruta del archivo, de forma invisible.
#' @examples
#' \dontrun{
#' explorar_incore()
#' explorar_incore(region = "Cusco")
#' explorar_incore(indicador = "SAL2", edicion = 2024)
#'
#' # Copia para guardar o compartir
#' explorar_incore("incorer-web.html")
#' }
#' @export
explorar_incore <- function(archivo = NULL,
                            abrir = interactive(),
                            region = NULL,
                            indicador = NULL,
                            edicion = NULL,
                            pantalla = NULL) {
  if (is.null(archivo)) {
    archivo <- file.path(tempdir(), "incorer-web.html")
  }
  if (!is.character(archivo) || length(archivo) != 1L ||
      !grepl("\\.html?$", archivo, ignore.case = TRUE)) {
    stop("`archivo` debe terminar en .html.", call. = FALSE)
  }
  if (!dir.exists(dirname(archivo))) {
    stop("No existe la carpeta '", dirname(archivo), "'.", call. = FALSE)
  }
  inicio <- .explorador_inicio(region, indicador, edicion, pantalla)
  writeLines(.explorador_html(inicio), archivo, useBytes = TRUE)
  archivo <- normalizePath(archivo, winslash = "/")
  if (isTRUE(abrir)) utils::browseURL(paste0("file://", archivo))
  invisible(archivo)
}

# Dirección con la que se abre la página, con los mismos parámetros que usa al
# navegar.
.explorador_inicio <- function(region = NULL, indicador = NULL, edicion = NULL,
                               pantalla = NULL) {
  pantallas <- c("inicio", "panorama", "region", "comparacion", "matriz",
                 "relacion", "brechas", "simulador", "ponderacion", "datos", "acerca")
  if (is.null(pantalla)) {
    pantalla <- if (!is.null(indicador)) "panorama" else
      if (!is.null(region)) "region" else "inicio"
  }
  pantalla <- .simplificar(pantalla)
  if (length(pantalla) != 1L || !pantalla %in% pantallas) {
    stop("`pantalla` debe ser una de estas: ", paste(pantallas, collapse = ", "),
         ".", call. = FALSE)
  }
  partes <- c(
    if (!is.null(edicion)) paste0("e=", .una_edicion(edicion)),
    if (!is.null(indicador)) paste0("d=", .un_dato(indicador)),
    if (!is.null(region)) {
      dic <- catalogo_region()
      paste0("r=", dic$codigo[match(.una_region(region), dic$nombre)])
    }
  )
  paste0("#/", pantalla,
         if (length(partes)) paste0("?", paste(partes, collapse = "&")))
}

# Un pilar o un indicador.
.un_dato <- function(x) {
  if (length(x) == 1L && (!is.na(.buscar_pilar(x)) ||
        .desde_siglas_ipe(toupper(trimws(x))) %in% catalogo_pilar()$codigo)) {
    return(.codigo_pilar(x))
  }
  .un_indicador(x)
}

# La página reúne en un archivo la plantilla, los estilos, el código, las letras
# y los datos.
.explorador_html <- function(inicio = "#/inicio") {
  carpeta <- system.file("explorador", package = "incorer", mustWork = TRUE)
  leer <- function(archivo) {
    paste(readLines(file.path(carpeta, archivo), encoding = "UTF-8",
                    warn = FALSE), collapse = "\n")
  }
  letra <- function(familia, archivo, pesos, anchos) {
    ruta <- file.path(carpeta, "fuentes", archivo)
    contenido <- readBin(ruta, "raw", file.size(ruta))
    paste0("@font-face{font-family:\"", familia, "\";font-weight:", pesos,
           ";font-stretch:", anchos,
           ";src:url(data:font/woff2;base64,",
           gsub("\\s", "", jsonlite::base64_enc(contenido)),
           ") format(\"woff2\")}")
  }
  partes <- list(
    ESTILOS = paste(
      letra("Archivo", "archivo-latin-wdth-normal.woff2", "100 900",
            "62% 125%"),
      leer("explorador.css"), sep = "\n"
    ),
    DATOS = gsub("</", "<\\/", .explorador_json(inicio), fixed = TRUE),
    CODIGO = paste(leer("calculos.js"), leer("graficos.js"),
                   leer("ayuda.js"),
                   leer("pantallas.js"), leer("explicacion.js"),
                   leer("pelicula.js"),
                   leer("imagen.js"), leer("resumen.js"),
                   leer("explorador.js"), sep = "\n")
  )
  pagina <- leer("explorador.html")
  for (parte in names(partes)) {
    pagina <- sub(paste0("{{", parte, "}}"), enc2utf8(partes[[parte]]), pagina,
                  fixed = TRUE)
  }
  pagina
}

.explorador_json <- function(inicio = "#/inicio") {
  jsonlite::toJSON(c(.explorador_datos(), inicio = inicio),
                   auto_unbox = TRUE, digits = NA,
                   na = "null", null = "null")
}

# Cada código tiene una matriz con una fila por edición y una columna por región,
# en el orden de `ediciones` y `regiones`.
.explorador_datos <- function() {
  ediciones <- .ediciones_base()
  regiones <- catalogo_region()
  regiones <- regiones[regiones$codigo != "PER", ]
  indicadores <- catalogo_indicadores()
  indicadores <- indicadores[indicadores$codigo != "GEN", ]

  matriz <- function(df, decimales) {
    m <- matrix(NA_real_, length(ediciones), nrow(regiones))
    m[cbind(match(df$edicion, ediciones),
            match(df$region, regiones$nombre))] <- df$valor
    round(m, decimales)
  }
  por_codigo <- function(df, codigos, columna, decimales) {
    df <- df[df$region %in% regiones$nombre, ]
    stats::setNames(lapply(codigos, function(i) {
      matriz(df[df[[columna]] == i, ], decimales)
    }), codigos)
  }

  puntajes <- .datos("puntaje", ediciones, .pilares, NULL)
  puntajes <- puntajes[puntajes$ind_cod != "GEN", ]
  generales <- .datos("puntaje", ediciones, NULL, "GEN")
  valores <- .datos("valor", ediciones, .pilares, NULL, incluir_peru = TRUE)

  escala <- .calcular_escala(.puntaje_y_valor(ediciones))
  fila <- function(df, i) match(paste(i, ediciones),
                                paste(df$ind_cod, df$edicion))
  escalas <- stats::setNames(lapply(indicadores$codigo, function(i) {
    unname(as.matrix(escala[fila(escala, i), c("origen", "pendiente")]))
  }), indicadores$codigo)

  # La descripción corresponde a la edición más reciente que tiene el indicador.
  reciente <- valores[order(-valores$edicion), ]
  ficha <- reciente[match(indicadores$codigo, reciente$ind_cod), ]
  texto <- function(x) {
    x <- stringr::str_squish(as.character(x))
    sub("\\.$", "", ifelse(is.na(x), "", x))
  }

  list(
    cita = citar_incore(max(ediciones)),
    bibtex = citar_incore(max(ediciones), "bibtex"),
    fuente = citar_incore(max(ediciones), "nota"),
    version = as.character(utils::packageVersion("incorer")),
    ediciones = I(ediciones),
    regiones = data.frame(c = regiones$codigo, n = regiones$nombre),
    pilares = data.frame(c = .pilares, n = .nombre_pilar(.pilares)),
    indicadores = data.frame(
      c = indicadores$codigo, p = indicadores$pilar_cod,
      n = indicadores$etiqueta, u = texto(ficha$unidad),
      f = texto(ficha$fuente),
      t = texto(.limpiar_nota(ficha$nota)),
      a = I(lapply(indicadores$codigo, function(i) {
        valores$anio[fila(valores, i)]
      }))
    ),
    grupos = lapply(incorer_get_region_groups(), function(x) {
      I(regiones$codigo[match(intersect(x, regiones$nombre), regiones$nombre)])
    }),
    puntaje = c(por_codigo(generales, c("GEN", .pilares), "pilar_cod", 6),
                por_codigo(puntajes, indicadores$codigo, "ind_cod", 6)),
    valor = por_codigo(valores, indicadores$codigo, "ind_cod", 6),
    nacional = .valor_nacional(valores, indicadores$codigo, ediciones),
    otro_puesto = .otro_puesto(rbind(generales, puntajes), regiones),
    escala = escalas,
    otra_escala = I(.otra_escala(escala)),
    mapa = .explorador_mapa(regiones)
  )
}

# Valor del Perú en cada indicador, por edición.
.valor_nacional <- function(valores, codigos, ediciones) {
  peru <- valores[valores$region == "Perú", ]
  fila <- function(i) match(paste(i, ediciones), paste(peru$ind_cod, peru$edicion))
  stats::setNames(lapply(codigos, function(i) round(peru$valor[fila(i)], 6)),
                  codigos)
}

# Puestos de la base que no siguen el orden de sus propios puntajes.
.otro_puesto <- function(puntajes, regiones) {
  df <- puntajes[puntajes$region %in% regiones$nombre & !is.na(puntajes$valor), ]
  dato <- ifelse(df$ind_cod == "GEN", df$pilar_cod, df$ind_cod)
  puesto <- stats::ave(df$valor, df$edicion, dato, FUN = .puesto)
  distinto <- which(df$posicion != puesto)
  data.frame(e = df$edicion[distinto], d = dato[distinto],
             r = regiones$codigo[match(df$region[distinto], regiones$nombre)],
             k = df$posicion[distinto], calculado = puesto[distinto])
}

# Indicadores que en alguna edición usan una escala distinta de la habitual.
.otra_escala <- function(escala) {
  cero <- -escala$origen / escala$pendiente
  diez <- (10 - escala$origen) / escala$pendiente
  tipico <- function(x) stats::ave(x, escala$ind_cod, FUN = stats::median)
  rango <- abs(tipico(diez) - tipico(cero))
  distinta <- abs(cero - tipico(cero)) > rango * 0.01 |
    abs(diez - tipico(diez)) > rango * 0.01
  paste(escala$ind_cod, escala$edicion)[distinta]
}

# Límites como trazos de SVG, en una proyección plana de 1000 unidades de alto.
.explorador_mapa <- function(regiones, alto = 1000) {
  mapa <- incorer::peru_mapa
  caja <- sf::st_bbox(mapa)
  ancho_grado <- cos(mean(caja[c("ymin", "ymax")]) * pi / 180)
  factor <- alto / (caja[["ymax"]] - caja[["ymin"]])
  x <- function(v) round((v - caja[["xmin"]]) * ancho_grado * factor, 1)
  y <- function(v) round((caja[["ymax"]] - v) * factor, 1)

  plano <- suppressWarnings(sf::st_set_crs(mapa, NA))
  mapa <- plano[match(regiones$nombre, plano$region), ]
  trazos <- vapply(sf::st_geometry(mapa), function(g) {
    if (inherits(g, "POLYGON")) g <- list(g)
    anillos <- unlist(lapply(g, unclass), recursive = FALSE)
    paste(vapply(anillos, function(a) {
      paste0("M", paste(x(a[, 1]), y(a[, 2]), sep = " ", collapse = "L"), "Z")
    }, character(1)), collapse = "")
  }, character(1))
  centros <- vapply(sf::st_geometry(mapa), .centro_rotulo, numeric(2))
  list(ancho = x(caja[["xmax"]]), alto = alto, trazos = trazos,
       x = x(centros[1, ]), y = y(centros[2, ]))
}

# Punto de una región donde cabe mejor su código. Las distancias verticales se amplían,
# porque el código es más ancho que alto.
.centro_rotulo <- function(region, proporcion = 2) {
  escala <- c(1, proporcion)
  region <- sf::st_sfc(region * diag(escala))
  puntos <- sf::st_make_grid(region, n = 40, what = "centers")
  puntos <- puntos[lengths(sf::st_intersects(puntos, region)) > 0]
  distancia <- sf::st_distance(puntos, sf::st_boundary(region))
  as.numeric(sf::st_coordinates(puntos[which.max(distancia)])) / escala
}
