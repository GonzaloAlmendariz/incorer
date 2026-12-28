.pesos_pilares <- function(pesos) {
  ejemplo <- "`pesos` debe ser un vector con nombres, por ejemplo c(EDU = 2, SAL = 2)."
  if (missing(pesos) || !is.numeric(pesos) || !length(pesos) || is.null(names(pesos)) ||
      any(!nzchar(names(pesos))) || any(!is.finite(pesos))) {
    stop(ejemplo, call. = FALSE)
  }
  codigos <- vapply(names(pesos), .un_pilar, character(1), USE.NAMES = FALSE)
  if (anyDuplicated(codigos)) {
    stop("`pesos` tiene un pilar repetido.", call. = FALSE)
  }
  if (any(pesos < 0)) stop("Los pesos no pueden ser negativos.", call. = FALSE)
  todos <- stats::setNames(rep(1, length(.pilares)), .pilares)
  todos[codigos] <- pesos
  if (sum(todos) == 0) {
    stop("Al menos un pilar debe tener un peso mayor que 0.", call. = FALSE)
  }
  todos
}

#' Puntaje general con otros pesos para los pilares
#'
#' En el INCORE los seis pilares pesan lo mismo. `ponderar_pilares()` calcula el
#' puntaje general y el puesto de cada región con otros pesos. El resultado es un
#' ejercicio propio y no un dato del IPE.
#'
#' @inheritParams parametros
#' @param pesos Vector con el peso de los pilares, por código o nombre, por
#'   ejemplo `c(EDU = 2, SAL = 2)`. Los pilares que no se indican pesan 1. Solo
#'   importa la proporción entre los pesos.
#' @return Un tibble con el puntaje y el puesto publicados, los que se obtienen
#'   con los nuevos pesos y los puestos que gana o pierde cada región, en
#'   `cambio`. Las regiones van de mayor a menor puntaje.
#' @seealso [rango_puestos()] para conocer el rango de puestos de cada región.
#' @family metodo
#' @examples
#' \dontrun{
#' ponderar_pilares(2025, c(EDU = 2, SAL = 2))
#'
#' # Sin el pilar Entorno económico
#' ponderar_pilares(2025, c(ECO = 0))
#' }
#' @export
ponderar_pilares <- function(edicion = NULL, pesos) {
  edicion <- .una_edicion(edicion)
  pesos <- .pesos_pilares(pesos)
  x <- .pilares_coherentes(edicion)
  puntaje <- as.numeric(x$puntajes %*% (pesos / sum(pesos)))
  salida <- tibble::tibble(
    region = rownames(x$puntajes),
    puntaje_publicado = x$general,
    puntaje = puntaje,
    puesto_publicado = .puesto(x$general),
    puesto = .puesto(puntaje)
  )
  salida$cambio <- salida$puesto_publicado - salida$puesto
  salida[order(-salida$puntaje), ]
}
