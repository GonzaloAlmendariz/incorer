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
  propios <- .incorer$indicadores
  if (is.null(propios)) return(df)
  i <- match(df$codigo, propios$codigo)
  df$nombre <- dplyr::coalesce(propios$nombre[i], df$nombre)
  # Los indicadores nuevos van al final de su pilar.
  nuevos <- propios[!propios$codigo %in% df$codigo, c("codigo", "nombre")]
  df <- rbind(df, nuevos)
  pilar <- match(substr(df$codigo, 1, 3), catalogo_pilar()$codigo)
  df[order(pilar, suppressWarnings(as.integer(substring(df$codigo, 4)))), ]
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

# Código de cada indicador que escribe el usuario, por número o por nombre.
.codigo_desde_nombre <- function(x) {
  dic <- catalogo_indicadores()
  # Un número puede pasar de un indicador retirado a otro. Vale el vigente.
  propios <- .incorer$indicadores
  if (!is.null(propios)) {
    dic <- dic[order(dic$codigo %in% propios$codigo[!propios$vigente]), ]
  }
  inicial <- .catalogo_2025()
  numero <- stringr::str_match(x, "^\\s*(\\d+\\.\\d+)")[, 2]
  buscado <- .simplificar(.etiqueta_indicador(x))
  salida <- dplyr::coalesce(
    dic$codigo[match(buscado, .simplificar(dic$etiqueta))],
    inicial$codigo[match(buscado,
                         .simplificar(.etiqueta_indicador(inicial$nombre)))],
    ifelse(is.na(numero), NA_character_, dic$codigo[match(numero, dic$numero)])
  )
  salida[.simplificar(x) == "general"] <- "GEN"
  salida
}

# Palabras que distinguen a un indicador, sin artículos ni preposiciones.
.palabras <- function(x) {
  x <- strsplit(.simplificar(.etiqueta_indicador(x)), "[^a-z0-9]+")[[1]]
  unique(x[nchar(x) > 3 & !x %in% c("para", "como", "entre", "desde", "sobre")])
}

# Código de los indicadores de una base. El IPE puede renumerarlos al agregar o
# retirar alguno, así que el nombre vale más que el número. El número solo
# identifica a un indicador que cambió de redacción: los nombres comparten
# palabras o la unidad es la misma. Lo demás es un indicador nuevo y recibe el
# código siguiente de su pilar.
.codigos_base <- function(df) {
  inicial <- .catalogo_2025()
  inicial$numero <- stringr::str_extract(inicial$nombre, "^\\d+\\.\\d+")
  nombres <- .simplificar(.etiqueta_indicador(inicial$nombre))
  es_valor <- !df$unidad %in% .puntaje

  u <- unique(df[c("indicador", "pilar_cod")])
  u <- u[!is.na(u$indicador) & .simplificar(u$indicador) != "general", ]
  u$numero <- stringr::str_match(u$indicador, "^\\s*(\\d+\\.\\d+)")[, 2]
  u$codigo <- inicial$codigo[match(.simplificar(.etiqueta_indicador(u$indicador)),
                                   nombres)]
  ediciones <- function(i) unique(df$edicion[df$indicador %in% i])
  unidades <- function(i) {
    unique(.simplificar(df$unidad[df$indicador %in% i & es_valor]))
  }

  pendientes <- which(is.na(u$codigo))
  pendientes <- pendientes[order(numeric_version(
    ifelse(is.na(u$numero[pendientes]), "0", u$numero[pendientes])
  ))]
  for (i in pendientes) {
    candidato <- inicial$codigo[match(u$numero[i], inicial$numero,
                                      incomparables = NA)]
    if (is.na(candidato)) next
    iguales <- u$indicador[u$codigo %in% candidato]
    if (any(ediciones(iguales) %in% ediciones(u$indicador[i]))) next
    a <- .palabras(u$indicador[i])
    b <- .palabras(inicial$nombre[inicial$codigo == candidato])
    comunes <- length(intersect(a, b)) / max(1, min(length(a), length(b)))
    misma_unidad <- length(iguales) > 0 &&
      any(unidades(u$indicador[i]) %in% unidades(iguales))
    if (comunes >= 0.3 || misma_unidad) u$codigo[i] <- candidato
  }

  for (i in pendientes[is.na(u$codigo[pendientes])]) {
    pilar <- u$pilar_cod[i]
    if (is.na(pilar) || pilar == "GEN") next
    usados <- c(inicial$codigo, u$codigo)
    usados <- usados[startsWith(dplyr::coalesce(usados, ""), pilar)]
    u$codigo[i] <- paste0(pilar, max(as.integer(substring(usados, 4))) + 1L)
  }

  salida <- u$codigo[match(df$indicador, u$indicador)]
  salida[.simplificar(df$indicador) == "general"] <- "GEN"
  salida
}

# Las opciones que contienen el texto van antes que las de escritura parecida.
.cercanas <- function(x, opciones) {
  unlist(lapply(.simplificar(x), function(v) {
    simple <- .simplificar(opciones)
    contiene <- grepl(v, simple, fixed = TRUE)
    if (any(contiene)) return(which(contiene))
    which(agrepl(v, simple, max.distance = 0.2))
  }))
}

.no_encontrado <- function(x, que, opciones, lista, rotulos = opciones) {
  cercanas <- unique(rotulos[.cercanas(x, opciones)])
  sugerencia <- if (length(cercanas) && length(cercanas) <= 6) {
    paste0(" Opciones parecidas: ", paste(cercanas, collapse = "; "), ".")
  } else {
    paste0(" La lista completa está en ", lista, ".")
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

# Código de cada pilar, o NA si no es un pilar.
.hallar_pilar <- function(x, usar_codigos = TRUE) {
  salida <- .buscar_pilar(x)
  if (!isTRUE(usar_codigos)) return(salida)
  codigos <- catalogo_pilar()$codigo
  dplyr::coalesce(
    codigos[match(.desde_siglas_ipe(toupper(trimws(x))), codigos)], salida
  )
}

.es_pilar <- function(x, usar_codigos = TRUE) {
  !is.na(.hallar_pilar(as.character(x), usar_codigos))
}

.codigo_pilar <- function(x, usar_codigos = TRUE) {
  x <- as.character(x)
  dic <- catalogo_pilar()
  salida <- .hallar_pilar(x, usar_codigos)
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
    .no_encontrado(x[is.na(salida)], "el indicador", dic$etiqueta,
                   "catalogo_indicadores()",
                   paste0(dic$etiqueta, " (", dic$codigo, ")"))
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
  if (is.null(x)) {
    stop("Falta `", nombre, "`, por ejemplo ", nombre, " = \"EDU2\". ",
         "La lista completa está en catalogo_indicadores().", call. = FALSE)
  }
  if (length(x) != 1L) {
    stop("`", nombre, "` debe ser un solo indicador, por ejemplo \"EDU2\". ",
         "La lista completa está en catalogo_indicadores().", call. = FALSE)
  }
  .codigo_indicador(x, usar_codigos, pilar)
}

.un_pilar <- function(x, usar_codigos = TRUE) {
  if (is.null(x)) {
    stop("Falta `pilar`, por ejemplo pilar = \"EDU\". ",
         "La lista completa está en catalogo_pilar().", call. = FALSE)
  }
  if (length(x) != 1L) {
    stop("`pilar` debe ser un solo pilar, por ejemplo \"EDU\". ",
         "La lista completa está en catalogo_pilar().", call. = FALSE)
  }
  .codigo_pilar(x, usar_codigos)
}

# Pilar indicado o, si falta, el de los indicadores pedidos.
.pilar_de <- function(pilar, indicadores, usar_codigos = TRUE) {
  if (!is.null(pilar) || is.null(indicadores) || identical(indicadores, "ALL")) {
    return(.un_pilar(pilar, usar_codigos))
  }
  dic <- catalogo_indicadores()
  codigos <- .codigo_indicador(indicadores, usar_codigos)
  pilares <- unique(dic$pilar_cod[match(codigos, dic$codigo)])
  if (length(pilares) > 1) {
    stop("Los indicadores pertenecen a pilares distintos: ",
         paste(.nombre_pilar(pilares), collapse = ", "),
         ". Este gráfico admite indicadores de un solo pilar.", call. = FALSE)
  }
  pilares
}

# Indicadores de un pilar: todos o los que se pidan, en el orden del índice.
.indicadores_pilar <- function(indicadores, pilar, usar_codigos = TRUE) {
  if (is.null(indicadores) || identical(indicadores, "ALL")) {
    dic <- catalogo_indicadores()
    return(dic$codigo[dic$pilar_cod == pilar])
  }
  .codigo_indicador(indicadores, usar_codigos, pilar)
}
