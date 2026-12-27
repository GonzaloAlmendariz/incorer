# Lectura de la base --------------------------------------------------------

.url_base <- paste0(
  "https://incore-spaces.nyc3.digitaloceanspaces.com/documents/",
  "1752079464_INCORE_2025_OpenData_1752079464.xlsx"
)

.puntaje <- "Puntaje del 0 al 10"

#' Base de datos que usa el paquete
#'
#' Todas las funciones de tablas y gráficos leen la misma base. Por defecto es
#' la base abierta del INCORE 2025, que contiene las ediciones de 2016 a 2025.
#' `incore_base()` permite cambiarla por otra edición publicada por el IPE, por
#' un archivo de Excel guardado en el equipo o por una tabla ya cargada en R.
#'
#' La base se lee en el momento. Si trae indicadores que no estaban en el INCORE
#' 2025, que cambiaron de nombre o que ya no tienen dato, un mensaje los enumera.
#' Cada indicador se reconoce por su nombre, aunque el IPE cambie su número. Uno
#' nuevo recibe el código siguiente de su pilar, por ejemplo `LAB8`.
#'
#' El cambio dura hasta que se cierra la sesión. Para volver a la base inicial
#' se usa `incore_base("inicial")`.
#'
#' @param base Dirección web, ruta de un archivo `.xlsx` o data frame. Si se
#'   omite, la función devuelve la base en uso.
#' @return La base en uso: una dirección, una ruta o un data frame. Si se cambió
#'   la base, el resultado es invisible.
#' @examples
#' incore_base()
#'
#' \dontrun{
#' # Archivo descargado de https://incoreperu.pe/recursos/banco-datos
#' incore_base("datos/INCORE_2026.xlsx")
#' general_barras(2026)
#'
#' incore_base("inicial")
#' }
#' @export
incore_base <- function(base = NULL) {
  actual <- if (is.null(.incorer$base)) .url_base else .incorer$base
  if (is.null(base)) return(actual)

  if (identical(base, "inicial")) {
    nueva <- NULL
  } else if (is.data.frame(base)) {
    nueva <- base
  } else {
    .validar_ruta(base)
    if (!.es_url(base) && !file.exists(base)) {
      stop("No existe el archivo '", base, "'.", call. = FALSE)
    }
    nueva <- base
  }
  anterior <- .incorer$base
  .incorer$base <- nueva
  .olvidar_base()
  # La base se lee de inmediato porque los catálogos dependen de ella. Si no es
  # del INCORE, se conserva la anterior.
  if (!is.null(nueva)) {
    tryCatch(.leer_base(), error = function(e) {
      .incorer$base <- anterior
      stop(conditionMessage(e), call. = FALSE)
    })
  }
  invisible(incore_base())
}

#' Descargar de nuevo la base
#'
#' La base descargada se guarda en la carpeta de caché del usuario
#' (`tools::R_user_dir("incorer", "cache")`) para no repetir la descarga en cada
#' sesión. Esta función borra las copias guardadas. La siguiente consulta vuelve
#' a descargar la base.
#'
#' @return `TRUE`, de forma invisible.
#' @examples
#' \dontrun{
#' incore_actualizar()
#' }
#' @export
incore_actualizar <- function() {
  unlink(list.files(.carpeta_cache(), "^incore_.*\\.xlsx$", full.names = TRUE))
  .olvidar_base()
  invisible(TRUE)
}

.olvidar_base <- function() {
  .incorer$clave <- NULL
  .incorer$tabla <- NULL
  .incorer$indicadores <- NULL
}

.guardar_base <- function(clave, tabla) {
  .incorer$clave <- clave
  .incorer$tabla <- tabla
  .incorer$indicadores <- .indicadores_base(tabla)
  .avisar_cambios(.incorer$indicadores)
}

# Nombre de cada indicador en la edición más reciente que lo incluye. `vigente`
# indica si está en la última edición de la base.
.indicadores_base <- function(tabla) {
  df <- tabla[!is.na(tabla$ind_cod) & tabla$ind_cod != "GEN", ]
  df <- df[order(-df$edicion), c("ind_cod", "indicador", "edicion")]
  df <- df[!duplicated(df$ind_cod), ]
  inicial <- .catalogo_2025()
  antes <- inicial$nombre[match(df$ind_cod, inicial$codigo)]
  con_numero <- grepl("^\\d+\\.\\d+", df$indicador)
  numero <- stringr::str_extract(antes, "^\\d+\\.\\d+")
  tibble::tibble(
    codigo = df$ind_cod,
    nombre = ifelse(con_numero | is.na(numero), df$indicador,
                    paste(numero, df$indicador)),
    vigente = df$edicion == max(tabla$edicion, na.rm = TRUE),
    antes = antes
  )
}

# Informa los indicadores que no coinciden con los de la edición 2025.
.avisar_cambios <- function(x) {
  lista <- function(texto, filas) {
    if (any(filas)) {
      paste0(texto, ": ", paste0(.etiqueta_indicador(x$nombre[filas]), " (",
                                 x$codigo[filas], ")", collapse = "; "), ".")
    }
  }
  nuevo <- is.na(x$antes)
  otro_nombre <- !nuevo & .simplificar(.etiqueta_indicador(x$nombre)) !=
    .simplificar(.etiqueta_indicador(x$antes))
  avisos <- c(
    lista("Indicadores que no estaban en el INCORE 2025", nuevo),
    lista("Indicadores con otro nombre", otro_nombre),
    lista("Indicadores sin dato en la última edición", !x$vigente)
  )
  if (length(avisos)) message(paste(avisos, collapse = "\n"))
  invisible(avisos)
}

.carpeta_cache <- function() {
  getOption("incorer.cache", tools::R_user_dir("incorer", "cache"))
}

.es_url <- function(x) grepl("^https?://", x, ignore.case = TRUE)

.validar_ruta <- function(ruta) {
  if (is.numeric(ruta)) {
    stop("El primer argumento es la ruta de la base. Para elegir la edición ",
         "escribe `edicion = ", ruta[1], "`.", call. = FALSE)
  }
  if (!is.character(ruta) || length(ruta) != 1L || is.na(ruta)) {
    stop("La base debe ser una dirección web, la ruta de un archivo .xlsx ",
         "o un data frame.", call. = FALSE)
  }
  invisible(ruta)
}

# Descarga a un archivo temporal y lo mueve a la caché solo si es un Excel
# legible, para que una descarga interrumpida no quede guardada.
.descargar_base <- function(url, verbose = FALSE) {
  destino <- file.path(
    .carpeta_cache(),
    paste0("incore_", gsub("[^A-Za-z0-9]+", "_", basename(url)), ".xlsx")
  )
  if (file.exists(destino)) return(destino)

  if (verbose) message("Descargando la base del INCORE.")
  temporal <- tempfile(fileext = ".xlsx")
  anterior <- options(timeout = max(300, getOption("timeout")))
  on.exit(options(anterior), add = TRUE)
  estado <- tryCatch(
    suppressWarnings(
      utils::download.file(url, temporal, mode = "wb", quiet = TRUE)
    ),
    error = function(e) 1L
  )
  legible <- identical(as.integer(estado), 0L) &&
    !inherits(try(readxl::excel_sheets(temporal), silent = TRUE), "try-error")
  if (!legible) {
    stop("No se pudo descargar la base del INCORE. Revisa la conexión o ",
         "descarga el archivo desde https://incoreperu.pe/recursos/banco-datos ",
         "y cárgalo con incore_base(\"ruta/del/archivo.xlsx\").", call. = FALSE)
  }
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  if (file.copy(temporal, destino, overwrite = TRUE)) destino else temporal
}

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

# Números escritos como texto, también con coma decimal.
.a_numero <- function(x) {
  if (is.character(x)) x <- sub("^(-?\\d+),(\\d+)$", "\\1.\\2", trimws(x))
  suppressWarnings(as.numeric(x))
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
  salida
}

.columnas_base <- c("edicion", "pilar", "indicador", "unidad", "fuente", "nota",
                    "region", "etiqueta", "valor", "posicion", "anio")

.validar_ediciones <- function(x, disponibles, nombre = "ediciones",
                               minimo = 1L, maximo = Inf) {
  ejemplo <- if (minimo > 1) {
    paste0(max(disponibles) - 5, ":", max(disponibles))
  } else {
    max(disponibles)
  }
  if (is.null(x)) {
    stop("Falta `", nombre, "`, por ejemplo ", nombre, " = ", ejemplo, ".",
         call. = FALSE)
  }
  numero <- suppressWarnings(as.integer(as.character(x)))
  if (!length(numero) || anyNA(numero)) {
    omitir <- if (is.character(x) && length(x) && nombre %in% c("edicion", "ediciones")) {
      paste0(" Se puede omitir si los demás argumentos llevan su nombre, como ",
             "pilar = \"SAL\".")
    }
    stop("`", nombre, "` debe ser ", if (minimo > 1) "un rango de años" else "un año",
         ", por ejemplo ", ejemplo, ".", omitir, call. = FALSE)
  }
  numero <- sort(unique(numero))
  if (length(numero) < minimo) {
    stop("`", nombre, "` necesita al menos ", minimo, " ediciones, por ejemplo ",
         ejemplo, ".", call. = FALSE)
  }
  if (length(numero) > maximo) {
    stop("`", nombre, "` admite una sola edición.", call. = FALSE)
  }
  fuera <- setdiff(numero, disponibles)
  if (length(fuera)) {
    stop("La base no contiene ", paste(fuera, collapse = ", "),
         ". Ediciones disponibles: ", .rango_texto(disponibles),
         ". Con incore_base() se puede usar otra base.", call. = FALSE)
  }
  numero
}

.rango_texto <- function(x) {
  x <- sort(unique(x))
  if (length(x) > 2 && all(diff(x) == 1)) {
    paste(min(x), "a", max(x))
  } else {
    paste(x, collapse = ", ")
  }
}

#' Leer la base completa del INCORE
#'
#' Devuelve los puntajes de 0 a 10 y los valores originales de todos los
#' indicadores, con filtros opcionales. Para leer solo los puntajes se usa
#' [leer_incore()].
#'
#' La columna `edicion` es el año de publicación del índice. La columna `anio`
#' es el año del dato, que suele ser el anterior.
#'
#' @param ruta Dirección web, ruta de un archivo `.xlsx` o data frame. Por
#'   defecto es la base en uso, que se cambia con [incore_base()].
#' @param hoja Número o nombre de la hoja del Excel.
#' @param edicion Año o años de la edición.
#' @param anio Año o años del dato.
#' @param pilar Pilar o pilares, por código (`"EDU"`) o nombre.
#' @param indicador Indicador o indicadores, por código (`"EDU2"`), número
#'   (`"5.2"`) o nombre.
#' @param region Región o regiones, por código, nombre o grupo. Con `"ALL"` se
#'   incluyen todas.
#' @param unidad Unidad de medida. Con `"ALL"` se incluyen todas.
#' @param usar_codigos Si es `FALSE`, solo se aceptan nombres.
#' @param verbose Si es `TRUE`, informa los pasos de la lectura.
#' @return Un tibble con las columnas `edicion`, `pilar`, `indicador`, `unidad`,
#'   `fuente`, `nota`, `region`, `etiqueta`, `valor`, `posicion` y `anio`.
#' @examples
#' \dontrun{
#' leer_total(edicion = 2025, indicador = "EDU2", region = "gr_sur")
#' }
#' @export
leer_total <- function(ruta = incore_base(),
                       hoja = 1,
                       edicion = NULL,
                       anio = NULL,
                       pilar = NULL,
                       indicador = NULL,
                       region = NULL,
                       unidad = "ALL",
                       usar_codigos = TRUE,
                       verbose = TRUE) {
  df <- .filtrar_base(.leer_base(ruta, hoja, verbose), edicion, anio, pilar,
                      indicador, region, usar_codigos)
  if (!is.null(unidad) && !identical(unidad, "ALL")) {
    df <- df[df$unidad %in% sub("\\.$", "", unidad), ]
  }
  df <- dplyr::arrange(df[.columnas_base], .data$edicion, .data$anio,
                       .data$pilar, .data$indicador, .data$region)
  if (verbose) message("La consulta devuelve ", nrow(df), " filas.")
  df
}

#' Leer los puntajes del INCORE
#'
#' Devuelve solo los puntajes de 0 a 10. Los valores en su unidad original se
#' leen con [leer_total()].
#'
#' @inheritParams leer_total
#' @param agregar_codigos Si es `TRUE`, agrega las columnas `pilar_cod` e
#'   `ind_cod`.
#' @return Un tibble con las mismas columnas que [leer_total()].
#' @examples
#' \dontrun{
#' leer_incore(edicion = 2025, pilar = "SAL")
#' }
#' @export
leer_incore <- function(ruta = incore_base(),
                        hoja = 1,
                        edicion = NULL,
                        anio = NULL,
                        pilar = NULL,
                        indicador = NULL,
                        region = NULL,
                        usar_codigos = TRUE,
                        agregar_codigos = FALSE,
                        verbose = TRUE) {
  df <- .filtrar_base(.leer_base(ruta, hoja, verbose), edicion, anio, pilar,
                      indicador, region, usar_codigos)
  df <- df[df$unidad %in% .puntaje, ]
  columnas <- c(.columnas_base, if (agregar_codigos) c("pilar_cod", "ind_cod"))
  if (verbose) message("La consulta devuelve ", nrow(df), " filas de puntajes.")
  df[columnas]
}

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
         " para ", .rango_texto(ediciones), ".", call. = FALSE)
  }
  df
}

.ediciones_base <- function() sort(unique(.leer_base()$edicion))
