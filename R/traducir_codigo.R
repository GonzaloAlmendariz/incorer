#' Traducir códigos a nombres con un catálogo
#'
#' @param x Vector de códigos o nombres.
#' @param dic Catálogo con las columnas `codigo` y `nombre`. Con `NULL` se buscan los
#'   códigos de regiones, pilares e indicadores.
#' @return Un vector de nombres. Los elementos que no figuran en el catálogo se
#'   devuelven sin cambios, con una advertencia.
#' @family base
#' @examples
#' traducir_codigo(c("AQP", "CUS"))
#' traducir_codigo(c("AQP", "CUS"), catalogo_region())
#' @export
traducir_codigo <- function(x, dic = NULL) {
  if (is.null(dic)) {
    dic <- do.call(rbind, lapply(
      list(catalogo_region(), catalogo_pilar(), catalogo_indicadores()),
      function(catalogo) catalogo[c("codigo", "nombre")]
    ))
    dic$nombre <- .etiqueta_indicador(dic$nombre)
  }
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
