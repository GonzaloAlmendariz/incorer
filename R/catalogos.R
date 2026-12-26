# Catálogos -----------------------------------------------------------------

#' Catálogos de ediciones, pilares, indicadores y regiones
#'
#' Tablas de referencia con los códigos que aceptan las funciones del paquete.
#' No necesitan descargar la base, salvo `catalogo_anio()`, que lee las
#' ediciones disponibles en la base en uso si ya está cargada.
#'
#' `catalogo_indicador()` conserva el nombre exacto que figura en la base del
#' IPE. Si la base en uso ya se leyó, se toma el nombre de su edición más
#' reciente. `catalogo_indicadores()` agrega el pilar, el número y una etiqueta sin
#' numeración, que es la que usan los gráficos.
#'
#' @return Un tibble. Todos los catálogos tienen las columnas `codigo` y
#'   `nombre`. `catalogo_indicadores()` agrega `pilar_cod`, `pilar_nom`,
#'   `numero` y `etiqueta`.
#' @examples
#' catalogo_pilar()
#' catalogo_indicadores()
#' @name catalogos
NULL

#' @rdname catalogos
#' @export
catalogo_anio <- function() {
  ediciones <- if (is.null(.incorer$tabla)) 2016:2025 else .ediciones_base()
  tibble::tibble(codigo = as.character(ediciones),
                 nombre = as.character(ediciones))
}

#' @rdname catalogos
#' @export
catalogo_pilar <- function() {
  tibble::tibble(
    codigo = c("GEN", "ECO", "LAB", "INF", "SAL", "EDU", "INS"),
    nombre = c("Índice de Competitividad Regional", "Entorno económico",
               "Laboral", "Infraestructura", "Salud", "Educación",
               "Instituciones")
  )
}

#' @rdname catalogos
#' @export
catalogo_indicador <- function() {
  df <- .catalogo_2025()
  propios <- .incorer$nombres[df$codigo]
  if (!is.null(propios)) df$nombre <- dplyr::coalesce(unname(propios), df$nombre)
  df
}

.catalogo_2025 <- function() {
  tibble::tibble(
    codigo = c(
      "GEN","ECO1","ECO2","ECO3","ECO4","ECO5","ECO6","ECO7",
      "LAB1","LAB2","LAB3","LAB4","LAB5","LAB6","LAB7",
      "INF1","INF2","INF3","INF4","INF5","INF6","INF7",
      "SAL1","SAL2","SAL3","SAL4","SAL5","SAL6","SAL7",
      "EDU1","EDU2","EDU3","EDU4","EDU5","EDU6","EDU7",
      "INS1","INS2","INS3","INS4","INS5","INS6","INS7"
    ),
    nombre = c(
      "General",
      "1.1 PBI real en logaritmos",
      "1.2 Trabajadores en grandes empresas (más de 100 trabajadores)",
      "1.3 Gasto real pre cápita mensual",
      "1.4 Apertura externa",
      "1.5 Tenencia de cuentas",
      "1.6 Acceso al crédito",
      "1.7 Billeteras digitales",
      "2.1 Ingreso por hora por trabajo",
      "2.2 Formalidad laboral",
      "2.3 Trabajadores que ganan menos que el salario mínimo",
      "2.4 Jóvenes que no estudian ni trabajan",
      "2.5 Fuerza laboral educada",
      "2.6 Brecha de género en participación laboral",
      "2.7 Brecha de género en ingresos laborales",
      "3.1 Hogares con acceso a agua",
      "3.2 Hogares con acceso a saneamiento",
      "3.3 Continuidad en la provisión de agua",
      "3.4 Acceso a agua clorada",
      "3.5 Precio medio de electricidad",
      "3.6 Densidad del transporte aéreo nacional",
      "3.7 Uso de internet",
      "4.1 Desnutrición crónica",
      "4.2 Anemia infantil",
      "4.3 Vacunación",
      "4.4 Embarazo adolescente",
      "4.5 Cobertura del personal médico público",
      "4.6 Desabastecimiento de medicamentos",
      "4.7 Camas hospitalarias",
      "5.1 Conclusión secundaria",
      "5.2 Logro educativo en primaria en lectura",
      "5.3 Logro educativo en primaria en matemáticas",
      "5.4 Colegios con acceso a internet",
      "5.5 Locales escolares con acceso a electricidad",
      "5.6 Locales escolares con acceso a agua",
      "5.7 Locales escolares con acceso a desagüe",
      "6.1 Percepción de la gestión pública regional",
      "6.2 Recaudación municipal por habitante",
      "6.3 Atomización de proyectos",
      "6.4 Resolución de expedientes judiciales",
      "6.5 Conflictividad social",
      "6.6 Victimización por hechos delictivos",
      "6.7 Comisarías en buen estado"
    )
  )
}

#' @rdname catalogos
#' @export
catalogo_indicadores <- function() {
  df <- catalogo_indicador()
  pilares <- catalogo_pilar()
  df$pilar_cod <- substr(df$codigo, 1, 3)
  df$pilar_nom <- pilares$nombre[match(df$pilar_cod, pilares$codigo)]
  df$numero <- stringr::str_match(df$nombre, "^(\\d+\\.\\d+)")[, 2]
  df$etiqueta <- .etiqueta_indicador(df$nombre)
  df
}

#' @rdname catalogos
#' @export
catalogo_region <- function() {
  tibble::tibble(
    codigo = c("AMZ", "ANC", "APC", "AQP", "AYA", "CJM", "CUS", "HVC", "HCO",
               "ICA", "JUN", "LAL", "LAM", "LIM*", "LIMPR", "LOR", "MDD", "MOQ",
               "PAS", "PIU", "PUN", "SNM", "TAC", "TUM", "UCY", "PER"),
    nombre = c("Amazonas", "Áncash", "Apurímac", "Arequipa", "Ayacucho",
               "Cajamarca", "Cusco", "Huancavelica", "Huánuco", "Ica", "Junín",
               "La Libertad", "Lambayeque", "Lima*", "Lima Provincias",
               "Loreto", "Madre de Dios", "Moquegua", "Pasco", "Piura", "Puno",
               "San Martín", "Tacna", "Tumbes", "Ucayali", "Perú")
  )
}

#' Traducir códigos a nombres con un catálogo
#'
#' @param x Vector de códigos o nombres.
#' @param dic Catálogo con las columnas `codigo` y `nombre`.
#' @return Un vector de nombres. Los elementos que no figuran en el catálogo se
#'   devuelven sin cambios, con una advertencia.
#' @examples
#' traducir_codigo(c("AQP", "CUS"), catalogo_region())
#' @export
traducir_codigo <- function(x, dic) {
  if (!all(c("codigo", "nombre") %in% names(dic))) {
    if (!all(c("code", "label") %in% names(dic))) {
      stop("El catálogo debe tener las columnas `codigo` y `nombre`.",
           call. = FALSE)
    }
    dic <- data.frame(codigo = dic$code, nombre = dic$label)
  }
  x <- as.character(x)
  salida <- dic$nombre[match(x, dic$codigo)]
  salida <- ifelse(is.na(salida), x, salida)
  ajenos <- setdiff(x, c(dic$codigo, dic$nombre))
  if (length(ajenos)) {
    warning("Códigos no reconocidos: ", paste(ajenos, collapse = ", "),
            call. = FALSE)
  }
  salida
}

# Búsqueda por código o nombre ------------------------------------------------

# Minúsculas, sin tildes y sin espacios repetidos.
.simplificar <- function(x) {
  x <- chartr("áéíóúüñÁÉÍÓÚÜÑ", "aeiouunAEIOUUN", as.character(x))
  tolower(stringr::str_squish(x))
}

# "1.3 Gasto real pre cápita mensual" pasa a "Gasto real per cápita mensual".
.etiqueta_indicador <- function(nombre) {
  x <- sub("^\\d+\\.\\d+\\s*", "", nombre)
  x <- sub("pre cápita", "per cápita", x, fixed = TRUE)
  ifelse(x == "General", "Puntaje general", x)
}

.nombre_pilar <- function(codigo) {
  dic <- catalogo_pilar()
  dic$nombre[match(codigo, dic$codigo)]
}

.nombre_indicador <- function(codigo) {
  dic <- catalogo_indicadores()
  salida <- dic$etiqueta[match(codigo, dic$codigo)]
  ifelse(is.na(salida), codigo, salida)
}

.buscar_pilar <- function(x) {
  dic <- catalogo_pilar()
  simple <- .simplificar(x)
  salida <- dic$codigo[match(simple, .simplificar(dic$nombre))]
  # La base agrega el año al nombre del índice general.
  salida[startsWith(simple, "indice de competitividad regional")] <- "GEN"
  salida
}

# El número al inicio del nombre ("5.2") identifica al indicador aunque cambie
# la redacción entre ediciones.
.codigo_desde_nombre <- function(x) {
  dic <- catalogo_indicadores()
  numero <- stringr::str_match(x, "^\\s*(\\d+\\.\\d+)")[, 2]
  salida <- dic$codigo[match(numero, dic$numero)]
  salida[is.na(numero)] <- NA_character_
  # Sin número se compara el nombre con el de la base en uso y con el de 2025.
  sin_numero <- is.na(salida)
  buscado <- .simplificar(.etiqueta_indicador(x[sin_numero]))
  inicial <- .catalogo_2025()
  salida[sin_numero] <- dplyr::coalesce(
    dic$codigo[match(buscado, .simplificar(dic$etiqueta))],
    inicial$codigo[match(buscado,
                         .simplificar(.etiqueta_indicador(inicial$nombre)))]
  )
  salida[.simplificar(x) == "general"] <- "GEN"
  salida
}

.no_encontrado <- function(x, que, opciones) {
  cercanas <- unique(unlist(lapply(x, function(v) {
    opciones[grepl(.simplificar(v), .simplificar(opciones), fixed = TRUE) |
               agrepl(.simplificar(v), .simplificar(opciones),
                      max.distance = 0.2)]
  })))
  sugerencia <- if (length(cercanas) && length(cercanas) <= 6) {
    paste0(" Opciones parecidas: ", paste(cercanas, collapse = "; "), ".")
  } else {
    ""
  }
  stop("No se reconoce ", que, ": ", paste(x, collapse = ", "), ".",
       sugerencia, call. = FALSE)
}

# El IPE identifica los pilares con dos letras en sus publicaciones: "EE1" es
# el indicador ECO1.
.siglas_ipe <- c(EE = "ECO", LA = "LAB", IF = "INF", SA = "SAL", ED = "EDU",
                 IS = "INS")
.desde_siglas_ipe <- function(x) {
  partes <- stringr::str_match(x, "^(EE|LA|IF|SA|ED|IS)([1-9]?)$")
  ifelse(is.na(partes[, 1]), x,
         paste0(.siglas_ipe[partes[, 2]], partes[, 3]))
}

.codigo_pilar <- function(x, usar_codigos = TRUE) {
  x <- as.character(x)
  dic <- catalogo_pilar()
  salida <- .buscar_pilar(x)
  if (isTRUE(usar_codigos)) {
    por_codigo <- dic$codigo[match(.desde_siglas_ipe(toupper(trimws(x))),
                                   dic$codigo)]
    salida <- dplyr::coalesce(por_codigo, salida)
  }
  if (anyNA(salida)) {
    stop("No se reconoce el pilar: ", paste(x[is.na(salida)], collapse = ", "),
         ". Opciones: ",
         paste0(dic$nombre[-1], " (", dic$codigo[-1], ")", collapse = ", "),
         ".", call. = FALSE)
  }
  unique(salida)
}

.codigo_indicador <- function(x, usar_codigos = TRUE, pilar = NULL) {
  x <- as.character(x)
  dic <- catalogo_indicadores()
  salida <- .codigo_desde_nombre(x)
  if (isTRUE(usar_codigos)) {
    limpio <- .desde_siglas_ipe(toupper(gsub("\\s+", "", x)))
    por_codigo <- dic$codigo[match(limpio, dic$codigo)]
    # Dentro de un pilar, "3" equivale al tercer indicador.
    if (!is.null(pilar)) {
      por_numero <- dic$codigo[match(paste0(pilar, limpio), dic$codigo)]
      por_codigo <- dplyr::coalesce(por_codigo, por_numero)
    }
    salida <- dplyr::coalesce(por_codigo, salida)
  }
  if (anyNA(salida)) {
    .no_encontrado(x[is.na(salida)], "el indicador", dic$etiqueta)
  }
  salida <- unique(salida)
  if (!is.null(pilar)) {
    ajenos <- salida[substr(salida, 1, 3) != pilar]
    if (length(ajenos)) {
      stop("El indicador ", paste(ajenos, collapse = ", "),
           " no pertenece al pilar ", .nombre_pilar(pilar), ".", call. = FALSE)
    }
  }
  salida
}

.un_indicador <- function(x, usar_codigos = TRUE, pilar = NULL,
                          nombre = "indicador") {
  if (is.null(x) || length(x) != 1L) {
    stop("`", nombre, "` debe ser un solo indicador, por ejemplo \"EDU2\". ",
         "La lista completa está en catalogo_indicadores().", call. = FALSE)
  }
  .codigo_indicador(x, usar_codigos, pilar)
}

.un_pilar <- function(x, usar_codigos = TRUE) {
  if (is.null(x) || length(x) != 1L) {
    stop("`pilar` debe ser un solo pilar, por ejemplo \"EDU\". ",
         "La lista completa está en catalogo_pilar().", call. = FALSE)
  }
  .codigo_pilar(x, usar_codigos)
}

# Indicadores de un pilar: todos o los que se pidan, en el orden del índice.
.indicadores_pilar <- function(indicadores, pilar, usar_codigos = TRUE) {
  if (is.null(indicadores) || identical(indicadores, "ALL")) {
    dic <- catalogo_indicadores()
    return(dic$codigo[dic$pilar_cod == pilar])
  }
  .codigo_indicador(indicadores, usar_codigos, pilar)
}
