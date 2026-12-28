#' Grupos de regiones
#'
#' Un grupo permite pedir varias regiones con una sola palabra, por ejemplo
#' `regiones = "gr_sur"`. El paquete trae cinco: `gr_costa`, `gr_sierra`,
#' `gr_selva`, `gr_norte` y `gr_sur`. Una región puede estar en más de un grupo.
#'
#' @param groups Lista con nombres. Cada elemento es un vector de regiones.
#' @param replace Si es `TRUE`, reemplaza todos los grupos. Si es `FALSE`,
#'   agrega los nuevos y actualiza los que tengan el mismo nombre.
#' @return `incorer_get_region_groups()` devuelve la lista de grupos.
#'   `incorer_set_region_groups()` devuelve `TRUE`, de forma invisible.
#' @family regiones
#' @examples
#' names(incorer_get_region_groups())
#'
#' incorer_set_region_groups(list(gr_altiplano = c("Puno", "Cusco")))
#' resolver_regiones_grupos("gr_altiplano")
#' @name grupos_regiones
NULL

#' @rdname grupos_regiones
#' @export
incorer_set_region_groups <- function(groups, replace = FALSE) {
  if (!is.list(groups) || is.null(names(groups)) || any(names(groups) == "")) {
    stop("`groups` debe ser una lista con nombres, por ejemplo ",
         "list(gr_sur = c(\"Cusco\", \"Puno\")).", call. = FALSE)
  }
  groups <- lapply(groups, .nombre_region)
  .incorer$grupos <- if (isTRUE(replace)) {
    groups
  } else {
    modifyList(.incorer$grupos, groups)
  }
  invisible(TRUE)
}

#' @rdname grupos_regiones
#' @export
incorer_get_region_groups <- function() .incorer$grupos

#' Nombres de las regiones de una selección
#'
#' Convierte una selección de códigos, nombres, grupos y exclusiones en los
#' nombres que usa la base.
#'
#' @param regiones `"ALL"` o un vector de códigos (`"AQP"`), nombres
#'   (`"Arequipa"`) y grupos (`"gr_costa"`). Con un guion delante, el elemento
#'   se excluye: `c("gr_costa", "-Lima*")`. También puede ser una tabla con la columna
#'   `region`, como las que devuelve el paquete.
#' @param usar_codigos Si es `FALSE`, solo se aceptan nombres y grupos.
#' @return Un vector con los nombres de las regiones, o `"ALL"`.
#' @family regiones
#' @examples
#' resolver_regiones_grupos(c("gr_costa", "-Lima*", "CUS"))
#' @export
resolver_regiones_grupos <- function(regiones = "ALL", usar_codigos = TRUE) {
  if (is.null(regiones) || identical(regiones, "ALL")) return("ALL")
  .resolver_regiones(regiones, usar_codigos)
}

.resolver_regiones <- function(regiones, usar_codigos = TRUE) {
  # Una tabla del paquete, por ejemplo ya filtrada, sirve como selección.
  if (is.data.frame(regiones) && "region" %in% names(regiones)) regiones <- regiones$region
  regiones <- unique(as.character(regiones))
  if (anyNA(regiones)) {
    stop("La selección de regiones contiene un valor vacío (NA).", call. = FALSE)
  }
  # Un filtro sin resultados no equivale a pedir todas las regiones.
  if (!length(regiones)) {
    stop("La selección de regiones está vacía. Para incluir todas se usa \"ALL\".",
         call. = FALSE)
  }
  excluir <- startsWith(regiones, "-")
  todas <- setdiff(catalogo_region()$nombre, "Perú")

  expandir <- function(x) {
    unlist(lapply(x, function(v) {
      if (v == "ALL") return(todas)
      grupo <- .incorer$grupos[[v]]
      if (is.null(grupo)) .nombre_region(v, usar_codigos) else grupo
    }), use.names = FALSE)
  }

  incluidas <- if (all(excluir)) todas else expandir(regiones[!excluir])
  salida <- setdiff(incluidas, expandir(sub("^-", "", regiones[excluir])))
  if (!length(salida)) {
    stop("La selección de regiones quedó vacía.", call. = FALSE)
  }
  salida
}

.nombre_region <- function(x, usar_codigos = TRUE) {
  x <- as.character(x)
  dic <- catalogo_region()
  # La base usa algunas etiquetas distintas de los códigos del paquete.
  otros <- c("LBY" = "Lambayeque", "LIM PR" = "Lima Provincias",
             "LIM" = "Lima*")
  salida <- dic$nombre[match(.simplificar(x), .simplificar(dic$nombre))]
  if (isTRUE(usar_codigos)) {
    codigo <- toupper(.simplificar(x))
    salida <- dplyr::coalesce(dic$nombre[match(codigo, dic$codigo)],
                              unname(otros[codigo]), salida)
  }
  if (anyNA(salida)) {
    grupos <- startsWith(x, "gr_") & is.na(salida)
    if (any(grupos)) {
      stop("No existe el grupo ", paste(x[grupos], collapse = ", "),
           ". Grupos disponibles: ",
           paste(names(.incorer$grupos), collapse = ", "), ".", call. = FALSE)
    }
    faltan <- x[is.na(salida)]
    if (any(.simplificar(faltan) %in% c("lima", "callao", "lima metropolitana"))) {
      stop("El INCORE divide Lima en dos: \"Lima*\" reúne la provincia de Lima y ",
           "el Callao, y \"Lima Provincias\", las demás provincias.", call. = FALSE)
    }
    grupo <- intersect(paste0("gr_", .simplificar(faltan)), names(.incorer$grupos))
    if (length(grupo)) {
      stop("No se reconoce la región: ", paste(faltan, collapse = ", "),
           ". Los grupos de regiones se escriben con \"gr_\": ",
           paste0("\"", grupo, "\"", collapse = ", "), ".", call. = FALSE)
    }
    .codigo_desactivado(faltan, c(dic$codigo, names(otros)), usar_codigos)
    .no_encontrado(faltan, "la región", dic$nombre, "catalogo_region()")
  }
  unique(salida)
}
