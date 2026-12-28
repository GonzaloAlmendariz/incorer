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
  .cargar_base_propia()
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

# Con `usar_codigos = FALSE`, un código correcto no se reconoce.
.codigo_desactivado <- function(x, codigos, usar_codigos) {
  if (isTRUE(usar_codigos)) return(invisible())
  propios <- x[toupper(trimws(x)) %in% codigos]
  if (length(propios)) {
    stop("Con `usar_codigos = FALSE` solo se aceptan nombres, y ",
         .enumerar(propios), if (length(propios) == 1) " es un código." else
           " son códigos.", call. = FALSE)
  }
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
    .codigo_desactivado(x[is.na(salida)], dic$codigo, usar_codigos)
    ejemplo <- .con_su_nombre(x[is.na(salida)][1])
    if (!is.null(ejemplo)) {
      stop(x[is.na(salida)][1], " no es un pilar. Los demás argumentos llevan su nombre, como ",
           ejemplo, ".", call. = FALSE)
    }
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
    .codigo_desactivado(x[is.na(salida)], dic$codigo, usar_codigos)
    .no_encontrado(x[is.na(salida)], "el indicador", dic$etiqueta,
                   "catalogo_indicadores()",
                   paste0(dic$etiqueta, " (", dic$codigo, ")"))
  }
  salida <- unique(salida)
  if (!is.null(pilar)) {
    ajenos <- salida[substr(salida, 1, 3) != pilar]
    if (length(ajenos)) {
      stop(if (length(ajenos) == 1) "El indicador " else "Los indicadores ",
           .enumerar(ajenos),
           if (length(ajenos) == 1) " no pertenece" else " no pertenecen",
           " al pilar ", .nombre_pilar(pilar), ".", call. = FALSE)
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
.pilar_de <- function(pilar, indicadores, usar_codigos = TRUE, varios = FALSE) {
  if (!is.null(pilar) || is.null(indicadores) || identical(indicadores, "ALL")) {
    return(.un_pilar(pilar, usar_codigos))
  }
  dic <- catalogo_indicadores()
  codigos <- .codigo_indicador(indicadores, usar_codigos)
  pilares <- unique(dic$pilar_cod[match(codigos, dic$codigo)])
  if (length(pilares) > 1 && !varios) {
    stop("Los indicadores pertenecen a pilares distintos: ",
         paste(.nombre_pilar(pilares), collapse = ", "),
         ". Esta función admite indicadores de un solo pilar.", call. = FALSE)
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
