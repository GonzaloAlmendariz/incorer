#' Consistencia de los indicadores de cada pilar
#'
#' Un pilar resume varios indicadores en un número. El resumen representa mejor a
#' sus indicadores cuando estos se correlacionan, es decir, cuando una región con
#' puntaje alto en uno suele tenerlo también en los demás. `consistencia_pilares()`
#' lo mide con los puntajes de una edición. Es un cálculo propio, no del IPE.
#'
#' `alfa` es el alfa de Cronbach del pilar. Cerca de 1, sus indicadores están muy
#' correlacionados. Cerca de 0, miden aspectos distintos y conviene revisarlos por separado.
#' Puede ser negativo si varios van en sentido contrario.
#'
#' `con_su_pilar` es la correlación de Pearson de cada indicador con el promedio de
#' los demás indicadores de su pilar, y `con_el_general`, con el puntaje general. Una
#' correlación negativa indica que las regiones con mejor puntaje en ese indicador
#' suelen tener un puntaje más bajo en el resto.
#'
#' Una consistencia baja no es un error del índice. Un pilar puede reunir a propósito
#' aspectos distintos, como la seguridad y la recaudación municipal. Con 25 regiones,
#' una correlación pequeña puede deberse al azar.
#'
#' @inheritParams parametros
#' @return Un tibble con una fila por indicador y las columnas `pilar`, `alfa`,
#'   `codigo`, `indicador`, `con_su_pilar` y `con_el_general`, ordenado del pilar más
#'   consistente al menos consistente.
#' @seealso [comparar_metodos()] y [bivalor_correlaciones()].
#' @references Cronbach, L. J. (1951). Coefficient alpha and the internal structure
#'   of tests. *Psychometrika*, 16(3), 297-334. <https://doi.org/10.1007/BF02310555>
#' @family metodo
#' @examples
#' \dontrun{
#' x <- consistencia_pilares(2025)
#' unique(x[c("pilar", "alfa")])
#'
#' # Indicadores que van en sentido contrario al resto de su pilar
#' x[x$con_su_pilar < 0, ]
#' }
#' @export
consistencia_pilares <- function(edicion = NULL) {
  edicion <- .una_edicion(edicion)
  m <- .matriz_puntajes(edicion)
  general <- rowMeans(.por_pilar(m))
  pilar <- substr(colnames(m), 1, 3)
  # Con el mismo puntaje en todas las regiones no hay correlación.
  correlacion <- function(a, b) {
    suppressWarnings(stats::cor(a, b, use = "pairwise.complete.obs"))
  }
  partes <- lapply(intersect(.pilares, pilar), function(p) {
    x <- m[, pilar == p, drop = FALSE]
    con_pilar <- vapply(seq_len(ncol(x)), function(i) {
      if (ncol(x) == 1L) return(NA_real_)
      correlacion(x[, i], rowMeans(x[, -i, drop = FALSE], na.rm = TRUE))
    }, numeric(1))
    tibble::tibble(
      pilar = .nombre_pilar(p), alfa = .alfa(x), codigo = colnames(x),
      indicador = .nombre_indicador(colnames(x)), con_su_pilar = con_pilar,
      con_el_general = as.numeric(correlacion(x, general))
    )
  })
  salida <- do.call(rbind, partes)
  salida[order(-salida$alfa, salida$pilar, -salida$con_su_pilar), ]
}

# Alfa de Cronbach con las regiones que tienen dato en todos los indicadores.
.alfa <- function(x) {
  x <- x[stats::complete.cases(x), , drop = FALSE]
  k <- ncol(x)
  total <- stats::var(rowSums(x))
  if (k < 2L || nrow(x) < 3L || is.na(total) || total < 1e-12) return(NA_real_)
  k / (k - 1) * (1 - sum(apply(x, 2, stats::var)) / total)
}
