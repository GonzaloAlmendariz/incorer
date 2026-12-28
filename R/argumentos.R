.elegir <- function(x, opciones) {
  if (length(x) > 1) x <- x[1]
  if (!is.character(x) || length(x) != 1L || !x %in% opciones) {
    stop("`", deparse(substitute(x)), "` debe ser una de estas opciones: ",
         paste0("\"", opciones, "\"", collapse = ", "), ".", call. = FALSE)
  }
  x
}

.una_edicion <- function(edicion) {
  # Sin indicarla, la más reciente de la base.
  if (missing(edicion) || is.null(edicion)) edicion <- max(.ediciones_base())
  .validar_ediciones(edicion, .ediciones_base(), "edicion", maximo = 1L)
}

.varias_ediciones <- function(ediciones, minimo = 1L) {
  # Sin indicarlas, todas las de la base.
  if (missing(ediciones) || is.null(ediciones)) ediciones <- .ediciones_base()
  .validar_ediciones(ediciones, .ediciones_base(), "ediciones", minimo)
}

.validar_ediciones <- function(x, disponibles, nombre = "ediciones",
                               minimo = 1L, maximo = Inf) {
  ejemplo <- if (minimo > 1) {
    paste0(max(disponibles) - 5, ":", max(disponibles))
  } else {
    max(disponibles)
  }
  if (nombre == "desde") ejemplo <- max(disponibles) - 1L
  if (is.null(x)) {
    stop("Falta `", nombre, "`, por ejemplo ", nombre, " = ", ejemplo, ".",
         call. = FALSE)
  }
  # Los pesos y los valores llevan nombres, como en ponderar_pilares(c(SAL = 2)).
  con_nombres <- intersect(c("pesos", "cambios"), .argumentos_propios())
  if (!is.null(names(x)) && length(con_nombres)) {
    stop("`", nombre, "` debe ser un año, por ejemplo ", ejemplo,
         ". Se puede omitir si los demás argumentos llevan su nombre, como ",
         con_nombres[1], " = c(\"", names(x)[1], "\" = ", x[[1]], ").", call. = FALSE)
  }
  numero <- suppressWarnings(as.integer(as.character(x)))
  if (!length(numero) || anyNA(numero)) {
    omitir <- if (is.character(x) && length(x)) {
      ejemplos <- .con_su_nombre(x[1])
      if (is.null(ejemplos) && "pilar" %in% .argumentos_propios()) ejemplos <- "pilar = \"SAL\""
      if (nombre %in% c("edicion", "ediciones") && !is.null(ejemplos)) {
        paste0(" Se puede omitir si los demás argumentos llevan su nombre, como ", ejemplos, ".")
      } else if (!is.null(ejemplos)) {
        paste0(" Los demás argumentos llevan su nombre, como ", ejemplos, ".")
      }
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

# Argumento que corresponde a un texto escrito en el lugar de la edición: "Puno" es una
# región y "SAL", un pilar. Depende de los argumentos de la función que se llamó.
.con_su_nombre <- function(x) {
  regiones    <- c(catalogo_region()$nombre, catalogo_region()$codigo)
  indicadores <- c(.nombre_indicador(catalogo_indicadores()$codigo), catalogo_indicadores()$codigo)
  clases <- list(
    region      = regiones,
    pilar       = c(.nombre_pilar(.pilares), .pilares),
    regiones    = regiones,
    indicador   = indicadores,
    indicadores = indicadores
  )
  for (nombre in intersect(names(clases), .argumentos_propios())) {
    if (.simplificar(x) %in% .simplificar(clases[[nombre]])) {
      return(paste0(nombre, " = \"", x, "\""))
    }
  }
  NULL
}

# Argumentos de la función del paquete que se está usando.
.argumentos_propios <- function() {
  unlist(lapply(seq_len(sys.nframe()), function(i) {
    f <- sys.function(i)
    if (identical(environmentName(environment(f)), "incorer")) names(formals(f))
  }))
}

.rango_texto <- function(x) {
  x <- sort(unique(x))
  if (length(x) > 2 && all(diff(x) == 1)) {
    paste(min(x), "a", max(x))
  } else {
    paste(x, collapse = ", ")
  }
}

.una_region <- function(region, usar_codigos = TRUE) {
  ejemplo <- paste0("`", deparse(substitute(region)), "` debe ser una sola región, por ",
                    "ejemplo \"Cusco\".")
  if (missing(region) || is.null(region) || length(region) != 1L) stop(ejemplo, call. = FALSE)
  region <- .resolver_regiones(region, usar_codigos)
  if (length(region) != 1L || region == "Perú") stop(ejemplo, call. = FALSE)
  region
}

.requiere <- function(paquete, para) {
  if (!requireNamespace(paquete, quietly = TRUE)) {
    stop("Se necesita el paquete ", paquete, " para ", para,
         ". Se instala con install.packages(\"", paquete, "\").", call. = FALSE)
  }
}

.dos_ediciones <- function(desde, hasta) {
  if (missing(desde)) desde <- NULL
  disponibles <- .ediciones_base()
  if (missing(hasta) || is.null(hasta)) hasta <- max(disponibles)
  desde <- .validar_ediciones(desde, disponibles, "desde", maximo = 1L)
  hasta <- .validar_ediciones(hasta, disponibles, "hasta", maximo = 1L)
  if (desde >= hasta) {
    stop("`desde` debe ser una edición anterior a `hasta`.", call. = FALSE)
  }
  c(desde, hasta)
}

# Pilar indicado o, si se omite, el índice general.
.pilar_o_general <- function(pilar, usar_codigos = TRUE) {
  if (is.null(pilar)) "GEN" else .un_pilar(pilar, usar_codigos)
}

# `label_indicador` reúne lo que antes se pedía con tres argumentos:
# subtitulo_nombre, facet_label_nombre y etiquetas_indicadores. Todavía funcionan.
.elegir_label <- function(label_indicador, anterior = NULL) {
  if (is.logical(anterior)) anterior <- if (isTRUE(anterior)) "nombre" else "codigo"
  if (!is.null(anterior)) label_indicador <- anterior
  if (identical(label_indicador[1], "cod")) label_indicador <- "codigo"
  .elegir(label_indicador, c("nombre", "codigo"))
}
