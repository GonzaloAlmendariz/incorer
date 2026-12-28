#' Simular el puntaje de una región
#'
#' Calcula el puntaje que tendría una región si cambiara el valor de uno o más
#' indicadores y todo lo demás se mantuviera igual, también en las otras
#' regiones. Sirve para comparar escenarios y no es una predicción.
#'
#' @inheritParams parametros
#' @param region Una región, por código o nombre.
#' @param cambios Vector con los nuevos valores, en la unidad original de cada
#'   indicador, por ejemplo `c(SAL2 = 30, INF1 = 95)`.
#' @return Un tibble con una fila por indicador modificado, una por pilar
#'   afectado y una para el puntaje general. Las columnas `puesto_actual` y
#'   `puesto_simulado` indican la ubicación entre las 25 regiones.
#' @seealso [escala_indicadores()] para conocer los límites de cada indicador.
#' @family region
#' @examples
#' \dontrun{
#' simular_puntaje(2025, "Puno", c(SAL2 = 35, INF2 = 70))
#' }
#' @export
simular_puntaje <- function(edicion = NULL,
                            region,
                            cambios,
                            usar_codigos = TRUE) {

  # ---- Validaciones ----
  edicion <- .una_edicion(edicion)
  region  <- .una_region(region, usar_codigos)
  if (missing(cambios) || !is.numeric(cambios) || !length(cambios) || anyNA(cambios) ||
      is.null(names(cambios)) || any(!nzchar(names(cambios)))) {
    stop("`cambios` debe ser un vector numérico con nombres, por ejemplo ",
         "c(SAL2 = 30).", call. = FALSE)
  }
  codigos <- vapply(names(cambios), .un_indicador, character(1),
                    usar_codigos = usar_codigos, USE.NAMES = FALSE)
  if (anyDuplicated(codigos) || "GEN" %in% codigos) {
    stop("`cambios` debe tener indicadores distintos, sin el puntaje general.",
         call. = FALSE)
  }

  # ---- Datos ----
  df <- .puntaje_y_valor(edicion)
  escala <- .calcular_escala(df)
  propios <- df[df$region == region & !is.na(df$puntaje), ]
  ind <- propios[match(codigos, propios$ind_cod), ]
  escala <- escala[match(codigos, escala$ind_cod), ]
  faltan <- codigos[is.na(ind$puntaje) | is.na(escala$pendiente)]
  if (length(faltan)) {
    stop("La base no tiene datos suficientes de ",
         paste(faltan, collapse = ", "), " en ", edicion, ".", call. = FALSE)
  }

  # ---- Puntaje simulado ----
  nuevo <- .a_puntaje(unname(cambios), escala$origen, escala$pendiente)
  # Cada pilar promedia los indicadores con dato y el índice, los pilares.
  aporte <- (nuevo - ind$puntaje) /
    vapply(ind$pilar_cod, function(p) sum(propios$pilar_cod == p), numeric(1))

  gen <- .datos("puntaje", edicion, NULL, "GEN")
  afectados <- .pilares[.pilares %in% ind$pilar_cod]
  por_pilar <- vapply(afectados, function(p) sum(aporte[ind$pilar_cod == p]),
                      numeric(1))
  codigo_general <- c(afectados, "GEN")
  actual <- gen$valor[match(paste(region, codigo_general),
                            paste(gen$region, gen$pilar_cod))]
  simulado <- actual + c(por_pilar, sum(por_pilar) / length(.pilares))

  # ---- Puesto entre las 25 regiones ----
  puesto <- function(valor, otros) sum(otros > valor + 1e-9, na.rm = TRUE) + 1L
  otros <- function(codigo, indicador) {
    if (indicador) {
      df$puntaje[df$ind_cod == codigo & df$region != region]
    } else {
      gen$valor[gen$pilar_cod == codigo & gen$region != region]
    }
  }
  todos <- c(codigos, codigo_general)
  es_ind <- rep(c(TRUE, FALSE), c(length(codigos), length(codigo_general)))
  antes <- c(ind$puntaje, actual)
  luego <- c(nuevo, simulado)
  puestos <- function(x) {
    vapply(seq_along(todos), function(i) {
      puesto(x[i], otros(todos[i], es_ind[i]))
    }, integer(1))
  }

  # ---- Resultado ----
  tibble::tibble(
    nivel = c(rep("Indicador", length(codigos)),
              rep("Pilar", length(afectados)), "General"),
    codigo = todos,
    nombre = c(.nombre_indicador(codigos), .nombre_pilar(codigo_general)),
    valor_actual = c(ind$valor, rep(NA_real_, length(codigo_general))),
    valor_simulado = c(unname(cambios), rep(NA_real_, length(codigo_general))),
    puntaje_actual = unname(antes),
    puntaje_simulado = unname(luego),
    puesto_actual = puestos(antes),
    puesto_simulado = puestos(luego)
  )
}
