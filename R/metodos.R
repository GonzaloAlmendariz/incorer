# Otros métodos de cálculo del índice ------------------------------------------------

# Puntajes de los indicadores en una matriz de regiones por indicadores.
.matriz_puntajes <- function(edicion) {
  df <- .puntajes_coherentes(edicion)
  df <- df[!is.na(df$puntaje), ]
  regiones <- intersect(catalogo_region()$nombre, df$region)
  codigos <- intersect(catalogo_indicadores()$codigo, df$ind_cod)
  m <- matrix(NA_real_, length(regiones), length(codigos),
              dimnames = list(regiones, codigos))
  m[cbind(match(df$region, regiones), match(df$ind_cod, codigos))] <- df$puntaje
  m
}

.por_pilar <- function(m) {
  pilar <- substr(colnames(m), 1, 3)
  vapply(intersect(.pilares, pilar), function(p) {
    rowMeans(m[, pilar == p, drop = FALSE], na.rm = TRUE)
  }, numeric(nrow(m)))
}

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

#' @rdname comparar_metodos
#' @export
general_metodos <- function(edicion = NULL,
                            resaltar = NULL,
                            usar_codigos = TRUE) {
  edicion <- .una_edicion(edicion)
  df <- comparar_metodos(edicion)
  .g_rangos(
    df, .resaltadas(resaltar, df$region, usar_codigos),
    titulo = "Puesto según el método de cálculo",
    subtitulo = paste0(
      "Punto: puesto publicado, INCORE ", edicion, ". Franja: puestos que alcanza ",
      "con otras escalas, con la media geométrica o sin un indicador"
    )
  )
}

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
