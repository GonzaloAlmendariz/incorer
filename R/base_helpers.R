.puntaje <- "Puntaje del 0 al 10"

# Lee la base una sola vez por sesión.
.leer_base <- function(ruta = incore_base(), hoja = 1, verbose = FALSE) {
  if (is.data.frame(ruta)) {
    en_uso <- identical(ruta, .incorer$base)
    if (en_uso && identical(.incorer$clave, "tabla")) return(.incorer$tabla)
    tabla <- .normalizar_base(ruta)
    if (en_uso) .guardar_base("tabla", tabla)
    return(tabla)
  }
  .validar_ruta(ruta)
  archivo <- if (.es_url(ruta)) .descargar_base(ruta, verbose) else ruta
  if (!file.exists(archivo)) {
    stop("No existe el archivo '", archivo, "'.", call. = FALSE)
  }
  clave <- paste(normalizePath(archivo), hoja, file.mtime(archivo),
                 file.size(archivo))
  if (identical(clave, .incorer$clave)) return(.incorer$tabla)

  if (verbose) message("Leyendo la base del INCORE.")
  tabla <- .normalizar_base(.leer_excel(archivo, hoja))
  .guardar_base(clave, tabla)
  tabla
}

# "Año" pierde la virgulilla al simplificarse y queda como "ano".
.alias_columnas <- list(
  edicion   = c("edicion", "ano_edicion", "ano_de_edicion", "ano_de_la_edicion"),
  pilar     = c("pilar", "nom_pilar", "nombre_del_pilar"),
  indicador = c("indicador", "nom_indicador", "nombre_del_indicador"),
  unidad    = c("unidad", "unidad_de_medida", "unidades"),
  fuente    = c("fuente", "fuentes"),
  nota      = c("nota", "notas"),
  region    = c("region", "departamento", "regiones"),
  etiqueta  = c("etiqueta", "codigo", "abreviatura"),
  valor     = "valor",
  posicion  = c("posicion", "puesto", "ranking"),
  anio      = c("anio", "ano", "ano_del_dato", "ano_dato", "periodo")
)

.columnas_opcionales <- c("fuente", "nota", "etiqueta", "posicion", "anio")

.ubicar_columnas <- function(nombres) {
  nombres <- gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", .simplificar(nombres)))
  # El orden de los alias da la prioridad.
  vapply(.alias_columnas, function(a) {
    unname(stats::na.omit(match(a, nombres))[1])
  }, integer(1))
}

.faltan_columnas <- function(nombres) {
  posicion <- .ubicar_columnas(nombres)
  setdiff(names(posicion)[is.na(posicion)], .columnas_opcionales)
}

# La tabla puede estar en otra hoja o debajo de un título. Si la hoja pedida no
# tiene las columnas en la primera fila, se buscan en las primeras 15 filas y,
# cuando no se eligió una hoja, también en las demás.
.leer_excel <- function(archivo, hoja = 1) {
  if (inherits(try(readxl::excel_sheets(archivo), silent = TRUE), "try-error")) {
    stop("No se pudo leer '", archivo, "' como archivo de Excel. Puede estar incompleto o ",
         "tener otro formato.", call. = FALSE)
  }
  leer <- function(h, saltar = 0) {
    readxl::read_excel(archivo, sheet = h, skip = saltar, guess_max = 5000,
                       .name_repair = "minimal")
  }
  primera <- leer(hoja)
  if (!length(.faltan_columnas(names(primera)))) return(primera)
  hojas <- if (identical(as.numeric(hoja), 1)) readxl::excel_sheets(archivo) else hoja
  for (h in hojas) {
    inicio <- suppressMessages(readxl::read_excel(
      archivo, sheet = h, range = readxl::cell_rows(c(1, 15)),
      col_names = FALSE, col_types = "text"
    ))
    for (i in seq_len(nrow(inicio))) {
      if (!length(.faltan_columnas(unlist(inicio[i, ])))) return(leer(h, i - 1))
    }
  }
  primera
}

# Números escritos como texto, también con coma decimal, separador de miles o "%". Avisa si
# un texto no es un número, porque quedaría como un dato que falta.
.a_numero <- function(x) {
  if (!is.character(x)) return(suppressWarnings(as.numeric(x)))
  original <- trimws(x)
  x <- gsub("[[:space:]\u00a0]|%$", "", original)
  x <- sub("^(-?\\d+),(\\d+)$", "\\1.\\2", x)
  ingles  <- grepl("^-?\\d{1,3}(,\\d{3})+\\.\\d+$", x)
  espanol <- grepl("^-?\\d{1,3}(\\.\\d{3})+,\\d+$", x)
  x[ingles]  <- gsub(",", "", x[ingles])
  x[espanol] <- sub(",", ".", gsub(".", "", x[espanol], fixed = TRUE), fixed = TRUE)
  numero <- suppressWarnings(as.numeric(x))

  vacios <- c("", "-", "na", "nd", "sd", "s/d", "n/d", "n/a")
  ajenos <- unique(original[is.na(numero) & !is.na(original) &
                              !gsub(".", "", tolower(x), fixed = TRUE) %in% vacios])
  if (length(ajenos)) {
    warning("La columna de valores tiene textos que no son números: ",
            paste(utils::head(ajenos, 5), collapse = ", "),
            ". Se tratan como datos que faltan.", call. = FALSE)
  }
  numero
}

# Escribe las regiones como en el catálogo y avisa si alguna no se reconoce.
.regiones_base <- function(x) {
  dic <- catalogo_region()
  # El asterisco es una llamada a nota y puede faltar.
  otros <- c("lima" = "Lima*", "lima metropolitana" = "Lima*",
             "lima metropolitana y callao" = "Lima*",
             "lima y callao" = "Lima*", "lima region" = "Lima Provincias",
             "nacional" = "Perú")
  unicas <- unique(x)
  simple <- .simplificar(unicas)
  salida <- dplyr::coalesce(dic$nombre[match(simple, .simplificar(dic$nombre))],
                            unname(otros[simple]))
  ajenas <- unicas[is.na(salida) & !is.na(unicas)]
  if (length(ajenas)) {
    warning("La base tiene regiones que el paquete no reconoce: ",
            paste(ajenas, collapse = ", "), ". No se incluyen en los ",
            "gráficos.", call. = FALSE)
  }
  dplyr::coalesce(salida, unicas)[match(x, unicas)]
}

# Uniforma nombres de columnas, tipos y códigos.
.normalizar_base <- function(df) {
  posicion <- .ubicar_columnas(names(df))
  faltan <- .faltan_columnas(names(df))
  if (length(faltan)) {
    stop("La base no tiene las columnas esperadas del INCORE. Faltan: ",
         paste(faltan, collapse = ", "), ".", call. = FALSE)
  }

  salida <- lapply(posicion, function(i) if (is.na(i)) NA else df[[i]])
  salida <- tibble::as_tibble(salida)
  texto <- c("pilar", "indicador", "unidad", "fuente", "nota", "region",
             "etiqueta")
  salida[texto] <- lapply(salida[texto], function(x) {
    stringr::str_squish(as.character(x))
  })
  # La base termina algunas unidades con un punto.
  salida$unidad <- sub("\\.$", "", salida$unidad)
  entero <- c("edicion", "posicion", "anio")
  salida[entero] <- lapply(salida[entero], function(x) {
    suppressWarnings(as.integer(x))
  })
  salida$valor <- .a_numero(salida$valor)
  salida$region <- .regiones_base(salida$region)

  es_puntaje <- .simplificar(salida$unidad) %in%
    c("puntaje del 0 al 10", "puntaje 0 al 10", "puntaje (0 al 10)")
  salida$unidad[es_puntaje] <- .puntaje

  salida$pilar_cod <- .buscar_pilar(salida$pilar)
  salida$ind_cod <- .codigos_base(salida)
  .sin_repetidos(salida)
}

# Al unir archivos de dos años, las ediciones comunes quedan dos veces. Se conserva la
# primera fila de cada dato.
.sin_repetidos <- function(df) {
  llave     <- paste(df$edicion, df$pilar_cod, df$ind_cod, df$region, df$unidad %in% .puntaje)
  repetidas <- duplicated(llave) & !is.na(df$ind_cod)
  if (!any(repetidas)) return(df)
  primera   <- df$valor[match(llave[repetidas], llave)]
  distintas <- sum(abs(primera - df$valor[repetidas]) > 1e-9, na.rm = TRUE)
  warning("La base tiene ", sum(repetidas), " filas repetidas",
          if (distintas) paste0(", ", distintas, " con otro valor"),
          ". Se usa la primera de cada dato.", call. = FALSE)
  df[!repetidas, ]
}

.columnas_base <- c("edicion", "pilar", "indicador", "unidad", "fuente", "nota",
                    "region", "etiqueta", "valor", "posicion", "anio")

.filtrar_base <- function(df, edicion = NULL, anio = NULL, pilar = NULL,
                          indicador = NULL, region = NULL,
                          usar_codigos = TRUE) {
  if (!is.null(edicion)) {
    edicion <- .validar_ediciones(edicion, unique(df$edicion), "edicion")
    df <- df[df$edicion %in% edicion, ]
  }
  if (!is.null(anio)) {
    df <- df[df$anio %in% suppressWarnings(as.integer(as.character(anio))), ]
  }
  if (!is.null(pilar)) {
    df <- df[df$pilar_cod %in% .codigo_pilar(pilar, usar_codigos), ]
  }
  if (!is.null(indicador)) {
    df <- df[df$ind_cod %in% .codigo_indicador(indicador, usar_codigos), ]
  }
  if (!is.null(region) && !identical(region, "ALL")) {
    df <- df[df$region %in% .resolver_regiones(region, usar_codigos), ]
  }
  df
}

# Datos listos para tablas y gráficos: puntajes o valores originales, nunca
# mezclados.
.datos <- function(tipo = c("puntaje", "valor"), ediciones, pilar = NULL,
                   indicador = NULL, regiones = "ALL", usar_codigos = TRUE,
                   incluir_peru = FALSE, verbose = FALSE) {
  tipo <- match.arg(tipo)
  df <- .leer_base(verbose = verbose)
  df <- df[(df$unidad %in% .puntaje) == (tipo == "puntaje"), ]
  df <- df[df$edicion %in% ediciones, ]
  if (!is.null(pilar)) df <- df[df$pilar_cod %in% pilar, ]
  if (!is.null(indicador)) df <- df[df$ind_cod %in% indicador, ]

  if (identical(regiones, "ALL")) {
    if (!isTRUE(incluir_peru)) df <- df[df$region != "Perú", ]
  } else {
    elegidas <- .resolver_regiones(regiones, usar_codigos)
    if (isTRUE(incluir_peru)) elegidas <- union(elegidas, "Perú")
    df <- df[df$region %in% elegidas, ]
  }
  if (!nrow(df)) stop("No hay datos para esta selección.", call. = FALSE)

  sin_dato <- is.na(df$valor)
  if (all(sin_dato)) {
    stop("La base no tiene datos de ", paste(unique(df$ind_cod), collapse = ", "),
         " para ", .rango_texto(ediciones), ".", .con_dato_en(unique(df$ind_cod)),
         call. = FALSE)
  }
  df
}

# Ediciones en las que un indicador tiene dato, para el mensaje de error.
.con_dato_en <- function(codigo) {
  if (length(codigo) != 1L) return(NULL)
  base <- .leer_base()
  con  <- unique(base$edicion[base$ind_cod %in% codigo & !is.na(base$valor)])
  if (length(con)) paste0(" Tiene dato en ", .rango_texto(con), ".")
}

.ediciones_base <- function() sort(unique(.leer_base()$edicion))

# Puntaje y valor de cada indicador en una misma fila. La fila nacional no sigue
# la escala de las regiones y se excluye.
.puntaje_y_valor <- function(edicion = NULL, regiones = "ALL",
                             usar_codigos = TRUE) {
  if (is.null(edicion)) edicion <- .ediciones_base()
  llave <- c("edicion", "ind_cod", "region")
  puntajes <- .datos("puntaje", edicion, .pilares, NULL, regiones, usar_codigos)
  valores <- .datos("valor", edicion, .pilares, NULL, regiones, usar_codigos)
  puntajes <- puntajes[puntajes$ind_cod != "GEN" & puntajes$region != "Perú",
                       c(llave, "pilar_cod", "valor")]
  names(puntajes)[names(puntajes) == "valor"] <- "puntaje"
  dplyr::inner_join(puntajes, valores[c(llave, "valor", "unidad")], by = llave)
}
