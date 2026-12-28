# El puntaje es una función lineal del valor, limitada a 0 y 10. Los dos límites
# se obtienen con los puntajes intermedios.
.calcular_escala <- function(df) {
  medio <- df[!is.na(df$valor) & !is.na(df$puntaje) &
                df$puntaje > 1e-6 & df$puntaje < 10 - 1e-6, ]
  partes <- split(medio, list(medio$edicion, medio$ind_cod), drop = TRUE)
  filas <- lapply(partes, function(x) {
    if (length(unique(x$valor)) < 2) return(NULL)
    pendiente <- stats::cov(x$valor, x$puntaje) / stats::var(x$valor)
    origen <- mean(x$puntaje) - pendiente * mean(x$valor)
    data.frame(edicion = x$edicion[1], ind_cod = x$ind_cod[1],
               unidad = x$unidad[1], origen = origen, pendiente = pendiente)
  })
  dplyr::bind_rows(filas)
}

.a_puntaje <- function(valor, origen, pendiente) {
  pmin(10, pmax(0, origen + pendiente * valor))
}

#' Escala con la que cada valor se convierte en puntaje
#'
#' El INCORE convierte el valor de cada indicador en un puntaje de 0 a 10 con una
#' escala lineal. Esta función calcula, a partir de la base, el valor que recibe
#' el puntaje 0 y el que recibe el puntaje 10. Los valores fuera de esos límites
#' reciben 0 o 10.
#'
#' @inheritParams parametros
#' @return Un tibble con el código, el nombre y la unidad del indicador, el valor
#'   de los puntajes 0 y 10, y la columna `sentido`, que indica si un valor más
#'   alto aumenta o reduce el puntaje.
#' @family metodo
#' @examples
#' \dontrun{
#' escala_indicadores(2025)
#' }
#' @export
escala_indicadores <- function(edicion = NULL) {
  edicion <- .una_edicion(edicion)
  escala <- .calcular_escala(.puntaje_y_valor(edicion))
  codigos <- catalogo_indicadores()$codigo
  escala <- escala[order(match(escala$ind_cod, codigos)), ]
  tibble::tibble(
    codigo = escala$ind_cod,
    indicador = .nombre_indicador(escala$ind_cod),
    unidad = escala$unidad,
    puntaje_0 = round(-escala$origen / escala$pendiente, 4),
    puntaje_10 = round((10 - escala$origen) / escala$pendiente, 4),
    sentido = ifelse(escala$pendiente > 0, "Aumenta el puntaje",
                     "Reduce el puntaje")
  )
}

#' Verificar los puntajes de la base
#'
#' Vuelve a calcular los puntajes y los compara con los publicados. El puntaje de
#' un pilar es el promedio de sus indicadores y el puntaje general es el promedio
#' de los pilares. El puntaje de un indicador se calcula con la escala que se
#' repite en más ediciones. La fila Perú no se revisa.
#'
#' @param ediciones Ediciones que se revisan. Con `NULL` se revisan todas. La
#'   escala de los indicadores se compara siempre entre todas las ediciones.
#' @param tolerancia Diferencia a partir de la cual se informa un puntaje.
#' @return Un tibble con los puntajes que difieren del cálculo. Sin diferencias,
#'   no tiene filas.
#' @family base
#' @examples
#' \dontrun{
#' verificar_base()
#' }
#' @export
verificar_base <- function(ediciones = NULL, tolerancia = 0.005) {
  todas <- .ediciones_base()
  ediciones <- if (is.null(ediciones)) todas else .varias_ediciones(ediciones)

  df <- .puntaje_y_valor(todas)
  escala <- .calcular_escala(df)
  # Escala habitual: la mediana entre ediciones del origen y de la pendiente.
  habitual <- dplyr::summarise(
    escala, .by = "ind_cod",
    origen = stats::median(.data$origen),
    pendiente = stats::median(.data$pendiente)
  )
  ind <- dplyr::left_join(df, habitual, by = "ind_cod")
  ind <- ind[!is.na(ind$valor) & !is.na(ind$puntaje), ]
  ind$calculado <- .a_puntaje(ind$valor, ind$origen, ind$pendiente)

  gen <- .datos("puntaje", todas, NULL, "GEN")
  por_pilar <- gen[gen$pilar_cod != "GEN", ]
  general <- gen[gen$pilar_cod == "GEN", ]
  medias <- dplyr::summarise(
    df, calculado = mean(.data$puntaje, na.rm = TRUE),
    .by = c("edicion", "pilar_cod", "region")
  )
  pilar <- dplyr::inner_join(por_pilar, medias,
                             by = c("edicion", "pilar_cod", "region"))
  medias <- dplyr::summarise(
    por_pilar, calculado = mean(.data$valor), .by = c("edicion", "region")
  )
  general <- dplyr::inner_join(general, medias, by = c("edicion", "region"))

  fila <- function(x, nivel, codigo, publicado) {
    tibble::tibble(edicion = x$edicion, nivel = nivel, codigo = codigo,
                   region = x$region, publicado = publicado,
                   calculado = x$calculado)
  }
  salida <- dplyr::bind_rows(
    fila(general, "General", rep("GEN", nrow(general)), general$valor),
    fila(pilar, "Pilar", pilar$pilar_cod, pilar$valor),
    fila(ind, "Indicador", ind$ind_cod, ind$puntaje)
  )
  salida$diferencia <- salida$publicado - salida$calculado
  salida <- salida[salida$edicion %in% ediciones &
                     abs(salida$diferencia) > tolerancia, ]
  if (!nrow(salida)) message("Los puntajes coinciden con el cálculo.")
  salida
}
