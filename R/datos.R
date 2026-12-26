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
    .normalizar_base(base)
    nueva <- base
  } else {
    .validar_ruta(base)
    if (!.es_url(base) && !file.exists(base)) {
      stop("No existe el archivo '", base, "'.", call. = FALSE)
    }
    nueva <- base
  }
  .incorer$base <- nueva
  .olvidar_base()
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
  .incorer$nombres <- NULL
}

.guardar_base <- function(clave, tabla) {
  .incorer$clave <- clave
  .incorer$tabla <- tabla
  .incorer$nombres <- .nombres_recientes(tabla)
}

# Nombre de cada indicador en la edición más reciente de la base. Un indicador
# puede cambiar de nombre, como los de agua clorada y comisarías en 2026.
.nombres_recientes <- function(tabla) {
  df <- tabla[!is.na(tabla$ind_cod) & tabla$ind_cod != "GEN", ]
  df <- df[order(-df$edicion), c("ind_cod", "indicador")]
  df <- df[!duplicated(df$ind_cod), ]
  numero <- .catalogo_2025()
  numero <- stringr::str_extract(numero$nombre[match(df$ind_cod, numero$codigo)],
                                 "^\\d+\\.\\d+")
  con_numero <- grepl("^\\d+\\.\\d+", df$indicador)
  stats::setNames(ifelse(con_numero, df$indicador, paste(numero, df$indicador)),
                  df$ind_cod)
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
  tabla <- .normalizar_base(
    readxl::read_excel(archivo, sheet = hoja, guess_max = 5000)
  )
  .guardar_base(clave, tabla)
  tabla
}

# Uniforma nombres de columnas, tipos y códigos.
.normalizar_base <- function(df) {
  alias <- list(
    edicion   = c("edicion", "ano_edicion"),
    pilar     = c("pilar", "nom_pilar"),
    indicador = c("indicador", "nom_indicador"),
    unidad    = "unidad",
    fuente    = "fuente",
    nota      = "nota",
    region    = "region",
    etiqueta  = "etiqueta",
    valor     = "valor",
    posicion  = "posicion",
    anio      = c("anio", "ano")
  )
  # "Año" pierde la virgulilla al simplificarse y queda como "ano".
  nombres <- gsub("[^a-z0-9]+", "_", .simplificar(names(df)))
  posicion <- vapply(alias, function(a) match(TRUE, nombres %in% a), integer(1))

  faltan <- setdiff(names(alias)[is.na(posicion)],
                    c("fuente", "nota", "etiqueta", "posicion", "anio"))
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
  entero <- c("edicion", "posicion", "anio")
  salida[entero] <- lapply(salida[entero], function(x) {
    suppressWarnings(as.integer(x))
  })
  salida$valor <- suppressWarnings(as.numeric(salida$valor))

  es_puntaje <- .simplificar(salida$unidad) %in%
    c("puntaje del 0 al 10", "puntaje 0 al 10", "puntaje (0 al 10)")
  salida$unidad[es_puntaje] <- .puntaje

  salida$pilar_cod <- .buscar_pilar(salida$pilar)
  salida$ind_cod <- .codigo_desde_nombre(salida$indicador)
  salida
}

.columnas_base <- c("edicion", "pilar", "indicador", "unidad", "fuente", "nota",
                    "region", "etiqueta", "valor", "posicion", "anio")

.validar_ediciones <- function(x, disponibles, nombre = "ediciones",
                               minimo = 1L, maximo = Inf) {
  numero <- suppressWarnings(as.integer(as.character(x)))
  if (!length(numero) || anyNA(numero)) {
    stop("`", nombre, "` debe ser un año, por ejemplo ",
         max(disponibles), ".", call. = FALSE)
  }
  numero <- sort(unique(numero))
  if (length(numero) < minimo) {
    stop("`", nombre, "` necesita al menos ", minimo, " ediciones, por ejemplo ",
         max(disponibles) - 5, ":", max(disponibles), ".", call. = FALSE)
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
    df <- df[df$unidad %in% unidad, ]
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
