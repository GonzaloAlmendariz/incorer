#' Aporte de cada pilar e indicador a la diferencia entre dos regiones
#'
#' El puntaje general es el promedio de seis pilares y cada pilar, el promedio de
#' sus indicadores. Por eso la diferencia entre dos regiones se puede repartir de
#' forma exacta: un indicador aporta su diferencia de puntaje dividida entre el
#' número de indicadores de su pilar y entre seis. El reparto es un cálculo propio,
#' no un dato del IPE.
#'
#' `diferencia_regiones()` calcula el reparto y `general_diferencia()` lo dibuja.
#'
#' Un aporte positivo favorece a `region` y uno negativo, a `otra`. El aporte
#' describe cómo se forma el índice. No indica la causa de la diferencia.
#'
#' En 2025, el IPE publicó el puntaje de lectura con una escala distinta de la que
#' usa el puntaje general. En ese caso, el puntaje del indicador y el de su pilar se
#' calculan con la escala del puntaje general y difieren de los publicados.
#'
#' @inheritParams parametros
#' @param region,otra Las dos regiones que se comparan, por código o nombre.
#' @param pilar En `general_diferencia()`, con `NULL` se dibujan los seis pilares y
#'   con un pilar, por código o nombre, sus indicadores.
#' @return `diferencia_regiones()` devuelve un tibble con una fila para el puntaje general, una por pilar y una por
#'   indicador con dato. `puntaje_region` y `puntaje_otra` son los puntajes de 0 a
#'   10, y `aporte`, los puntos del puntaje general que explica cada fila. Los
#'   aportes de los pilares suman la diferencia total, y los de sus indicadores
#'   suman el aporte del pilar. `general_diferencia()` devuelve un gráfico de
#'   ggplot2.
#' @seealso [regiones_similares()] y [general_cambio()].
#' @family cambio
#' @examples
#' \dontrun{
#' x <- diferencia_regiones(2025, "Moquegua", "Puno")
#'
#' # Los indicadores que más favorecen a Moquegua
#' x <- x[x$nivel == "Indicador", ]
#' head(x[order(-x$aporte), ])
#'
#' general_diferencia(2025, "Moquegua", "Puno")
#' general_diferencia(2025, "Moquegua", "Puno", pilar = "INS")
#' }
#' @export
diferencia_regiones <- function(edicion = NULL,
                                region,
                                otra,
                                usar_codigos = TRUE) {

  # ---- Validaciones ----
  edicion <- .una_edicion(edicion)
  region  <- .una_region(region, usar_codigos)
  otra    <- .una_region(otra, usar_codigos)
  if (region == otra) {
    stop("`region` y `otra` deben ser distintas.", call. = FALSE)
  }

  # ---- Puntaje de los indicadores con dato en las dos regiones ----
  df <- .puntajes_coherentes(edicion)
  codigos <- intersect(catalogo_indicadores()$codigo, df$ind_cod)
  puntaje <- function(r) {
    x <- df[df$region == r, ]
    x$puntaje[match(codigos, x$ind_cod)]
  }
  ind <- tibble::tibble(codigo = codigos, a = puntaje(region), b = puntaje(otra))
  ind <- ind[!is.na(ind$a) & !is.na(ind$b), ]

  # ---- Aporte de cada indicador, de cada pilar y total ----
  pilar <- substr(ind$codigo, 1, 3)
  pilares <- intersect(.pilares, pilar)
  ind$aporte <- (ind$a - ind$b) / as.numeric(table(pilar)[pilar]) /
    length(pilares)

  media <- function(x) as.numeric(tapply(x, pilar, mean)[pilares])
  por_pilar <- tibble::tibble(codigo = pilares, a = media(ind$a),
                              b = media(ind$b))
  por_pilar$aporte <- (por_pilar$a - por_pilar$b) / length(pilares)
  general <- tibble::tibble(codigo = "GEN", a = mean(por_pilar$a),
                            b = mean(por_pilar$b))
  general$aporte <- general$a - general$b

  # ---- Resultado ----
  salida <- rbind(general, por_pilar, ind)
  tibble::tibble(
    nivel = rep(c("General", "Pilar", "Indicador"),
                c(1, nrow(por_pilar), nrow(ind))),
    codigo = salida$codigo,
    nombre = ifelse(salida$codigo %in% c("GEN", .pilares),
                    .nombre_pilar(salida$codigo),
                    .nombre_indicador(salida$codigo)),
    puntaje_region = salida$a,
    puntaje_otra = salida$b,
    aporte = salida$aporte
  )
}
