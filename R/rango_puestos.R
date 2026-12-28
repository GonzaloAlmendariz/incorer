#' Rango de puestos de cada región según el peso de los pilares
#'
#' Una diferencia de un puesto puede deberse a unas centésimas de puntaje.
#' `rango_puestos()` calcula el puesto de cada región con todas las combinaciones
#' en las que el peso de cada pilar baja, se mantiene o sube en la proporción
#' `variacion`. Con seis pilares son 729 combinaciones. Un rango amplio indica que
#' el puesto depende de los pesos y no solo de los resultados de la región.
#'
#' `general_ponderacion()` dibuja esos rangos.
#'
#' El rango solo considera los pesos. No incluye el error de muestreo de las
#' encuestas ni la elección de los indicadores.
#'
#' @inheritParams parametros
#' @param variacion Proporción en que cambia cada peso, mayor que 0 y menor que 1.
#'   Con `0.5`, cada pilar pesa 0.5, 1 o 1.5.
#' @return `rango_puestos()` devuelve un tibble con el puntaje y el puesto
#'   publicados, el mejor puesto y el más bajo que alcanza la región, y la
#'   proporción de combinaciones en las que conserva el puesto publicado.
#'   `general_ponderacion()` devuelve un gráfico de ggplot2.
#' @seealso [ponderar_pilares()] para elegir los pesos.
#' @references OCDE y Comisión Europea (2008). *Handbook on Constructing Composite
#'   Indicators: Methodology and User Guide*, sobre el análisis de sensibilidad de
#'   un índice.
#' @family metodo
#' @examples
#' \dontrun{
#' rango_puestos(2025)
#' general_ponderacion(2025, resaltar = "Cusco")
#' }
#' @export
rango_puestos <- function(edicion = NULL, variacion = 0.5) {

  # ---- Validaciones ----
  edicion <- .una_edicion(edicion)
  if (!is.numeric(variacion) || length(variacion) != 1L || is.na(variacion) ||
      variacion <= 0 || variacion >= 1) {
    stop("`variacion` debe ser un número mayor que 0 y menor que 1, por ",
         "ejemplo 0.5.", call. = FALSE)
  }

  # ---- Puestos con todas las combinaciones de pesos ----
  x <- .pilares_coherentes(edicion)
  pesos <- as.matrix(expand.grid(
    rep(list(1 + c(-variacion, 0, variacion)), length(.pilares))
  ))
  puntajes <- x$puntajes %*% t(pesos / rowSums(pesos))
  puestos <- apply(puntajes, 2, .puesto)
  publicado <- .puesto(x$general)

  # ---- Resultado ----
  salida <- tibble::tibble(
    region = rownames(x$puntajes),
    puntaje = x$general,
    puesto = publicado,
    puesto_mejor = apply(puestos, 1, min),
    puesto_menor = apply(puestos, 1, max),
    conserva = unname(rowMeans(puestos == publicado))
  )
  salida[order(-salida$puntaje), ]
}
