#' Puesto de cada región con otros métodos de cálculo
#'
#' Construir un índice obliga a tomar decisiones: cómo se lleva cada indicador a una
#' misma escala, cómo se resumen los pilares y qué indicadores se incluyen.
#' `comparar_metodos()` cambia una decisión a la vez y calcula el puesto de cada
#' región. Si el puesto se mantiene, no depende de esa decisión. El resultado es un
#' ejercicio propio y no un dato del IPE.
#'
#' `general_metodos()` dibuja el rango de puestos de cada región.
#'
#' El INCORE usa límites fijos para cada indicador y promedios simples. Las
#' alternativas son:
#'
#' * `media_geometrica`: los seis pilares se resumen con la media geométrica. Con un
#'   promedio simple, un pilar alto compensa por completo a uno bajo. Con la media
#'   geométrica lo compensa solo en parte.
#' * `puntuacion_z`: cada indicador se expresa como la distancia al promedio de las
#'   regiones, en desviaciones estándar. Así, todos los indicadores tienen la misma
#'   dispersión.
#' * `minimo_maximo`: en cada indicador, la región más baja de la edición recibe 0 y
#'   la más alta, 10.
#' * `orden`: cada indicador se reemplaza por el puesto que la región ocupa en él.
#'   Los valores extremos dejan de influir.
#' * `sin_uno_mejor` y `sin_uno_menor`: el mejor puesto y el más bajo cuando se
#'   retira un indicador, para cada uno de los indicadores.
#'
#' @inheritParams parametros
#' @return `comparar_metodos()` devuelve un tibble con una fila por región, de mayor
#'   a menor puntaje publicado: el puesto publicado, el de cada método, y
#'   `puesto_mejor` y `puesto_menor`, los extremos de todos ellos.
#'   `general_metodos()` devuelve un gráfico de ggplot2.
#' @seealso [rango_puestos()] para cambiar el peso de los pilares y
#'   [consistencia_pilares()] para saber si los indicadores de un pilar se correlacionan
#'   entre sí.
#' @references OCDE y Comisión Europea (2008). *Handbook on Constructing Composite
#'   Indicators: Methodology and User Guide*, sobre la normalización, la agregación
#'   y el análisis de sensibilidad de un índice.
#' @family metodo
#' @examples
#' \dontrun{
#' comparar_metodos(2025)
#' general_metodos(2025, resaltar = "Puno")
#' }
#' @export
comparar_metodos <- function(edicion = NULL) {
  edicion <- .una_edicion(edicion)
  m <- .matriz_puntajes(edicion)
  puesto <- function(x) .puesto(rowMeans(.por_pilar(x)))
  general <- rowMeans(.por_pilar(m))

  # Un indicador con el mismo puntaje en todas las regiones no las distingue.
  z <- apply(m, 2, function(x) {
    s <- stats::sd(x, na.rm = TRUE)
    if (is.na(s) || s < 1e-9) x * 0 else (x - mean(x, na.rm = TRUE)) / s
  })
  extremos <- apply(m, 2, function(x) {
    r <- range(x, na.rm = TRUE)
    if (diff(r) < 1e-9) x * 0 else (x - r[1]) / diff(r)
  })
  orden <- apply(m, 2, rank, na.last = "keep")
  # Sin un indicador que es el único de su pilar, el pilar entero desaparece.
  sin_uno <- vapply(seq_len(ncol(m)), function(i) puesto(m[, -i, drop = FALSE]),
                    integer(nrow(m)))

  salida <- tibble::tibble(
    region = rownames(m),
    puesto = .puesto(general),
    media_geometrica = .puesto(exp(rowMeans(log(pmax(.por_pilar(m), 1e-6))))),
    puntuacion_z = puesto(z),
    minimo_maximo = puesto(extremos),
    orden = puesto(orden),
    sin_uno_mejor = apply(sin_uno, 1, min),
    sin_uno_menor = apply(sin_uno, 1, max)
  )
  salida$puesto_mejor <- do.call(pmin, salida[-1])
  salida$puesto_menor <- do.call(pmax, salida[2:8])
  salida[order(-general), ]
}
