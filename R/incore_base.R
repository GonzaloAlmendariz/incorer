.url_base <- paste0(
  "https://incore-spaces.nyc3.digitaloceanspaces.com/documents/",
  "1752079464_INCORE_2025_OpenData_1752079464.xlsx"
)

.base_inicial <- function() getOption("incorer.base", .url_base)

# Los catálogos toman los nombres de la base ya leída. Con la opción `incorer.base`, la
# primera consulta la lee, para reconocer sus ediciones e indicadores.
.cargar_base_propia <- function() {
  if (is.null(.incorer$tabla) && !is.null(getOption("incorer.base")) &&
      !isTRUE(.incorer$leyendo)) {
    .incorer$leyendo <- TRUE
    on.exit(.incorer$leyendo <- FALSE)
    .leer_base()
  }
}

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
#' @section Ediciones anteriores:
#' El IPE revisa la metodología del índice y actualiza con ella los resultados de las
#' ediciones anteriores, que son los que contiene la base. El informe que se publicó en
#' cada año usó la metodología de ese momento, de modo que sus puestos pueden diferir.
#' Por ejemplo, Puno ocupa el puesto 23 en el informe INCORE 2021 y el 21 de la edición
#' 2021 en la base de 2025. Para comparar ediciones se usan los datos de una misma base.
#'
#' @details
#' El cambio dura hasta que se cierra la sesión. Para volver a la base inicial
#' se usa `incore_base("inicial")`. Con la opción `incorer.base`, un archivo del equipo
#' es la base inicial de todas las sesiones. Se escribe en el archivo `.Rprofile`:
#' `options(incorer.base = "C:/datos/INCORE_2026.xlsx")`.
#'
#' @param base Dirección web, ruta de un archivo `.xlsx` o data frame. Si se
#'   omite, la función devuelve la base en uso.
#' @references Instituto Peruano de Economía (2021). *Índice de Competitividad Regional
#'   (INCORE) 2021*, p. 15, sobre la metodología y las ediciones anteriores.
#' @return La base en uso: una dirección, una ruta o un data frame. Si se cambió
#'   la base, el resultado es invisible.
#' @family base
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
  actual <- if (is.null(.incorer$base)) .base_inicial() else .incorer$base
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
    # Con la ruta completa, la base se encuentra aunque cambie la carpeta de trabajo.
    nueva <- if (.es_url(base)) base else normalizePath(base, winslash = "/")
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
#' sesión. Esta función la descarga otra vez y reemplaza la copia. Si la descarga falla,
#' la copia anterior se conserva. Un archivo del equipo no se descarga: se lee de nuevo.
#'
#' @return `TRUE`, de forma invisible.
#' @family base
#' @examples
#' \dontrun{
#' incore_actualizar()
#' }
#' @export
incore_actualizar <- function() {
  ruta <- incore_base()
  if (is.character(ruta) && .es_url(ruta)) {
    tryCatch(.descargar_base(ruta, verbose = TRUE, de_nuevo = TRUE), error = function(e) {
      guardada <- if (file.exists(.copia_guardada(ruta))) " Se conserva la copia anterior."
      stop(conditionMessage(e), guardada, call. = FALSE)
    })
  }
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

.copia_guardada <- function(url) {
  file.path(.carpeta_cache(),
            paste0("incore_", gsub("[^A-Za-z0-9]+", "_", basename(url)), ".xlsx"))
}

# Descarga a un archivo temporal y lo mueve a la caché solo si es un Excel
# legible, para que una descarga interrumpida no quede guardada.
.descargar_base <- function(url, verbose = FALSE, de_nuevo = FALSE) {
  destino <- .copia_guardada(url)
  if (file.exists(destino) && !de_nuevo) return(destino)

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
