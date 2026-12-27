# Consultas sobre el índice: búsqueda, escala de puntajes, simulación, regiones
# similares y verificación de la base.

#' Buscar indicadores por palabra
#'
#' Busca en los nombres de los indicadores y de los pilares, sin distinguir
#' mayúsculas ni tildes.
#'
#' @param texto Una o más palabras. Se devuelven los indicadores que contienen
#'   todas las palabras de al menos un elemento.
#' @return Un tibble con `codigo`, `indicador` y `pilar`.
#' @examples
#' buscar_indicador("agua")
#' buscar_indicador(c("brecha", "embarazo"))
#' @export
buscar_indicador <- function(texto) {
  if (!is.character(texto) || !any(nzchar(trimws(texto)))) {
    stop("`texto` debe ser una palabra, por ejemplo \"agua\".", call. = FALSE)
  }
  dic <- catalogo_indicadores()
  dic <- dic[dic$codigo != "GEN", ]
  donde <- .simplificar(paste(dic$codigo, dic$etiqueta, dic$pilar_nom))
  coincide <- lapply(strsplit(.simplificar(texto[nzchar(texto)]), " "),
                     function(palabras) {
    Reduce(`&`, lapply(palabras, grepl, x = donde, fixed = TRUE))
  })
  dic <- dic[Reduce(`|`, coincide), ]
  if (!nrow(dic)) message("Ningún indicador contiene ese texto.")
  tibble::tibble(codigo = dic$codigo, indicador = dic$etiqueta,
                 pilar = dic$pilar_nom)
}

# Escala ------------------------------------------------------------------------

# Puntaje y valor de cada indicador en una misma fila. La fila nacional no sigue
# la escala de las regiones y se excluye.
.puntaje_y_valor <- function(edicion = NULL, regiones = "ALL",
                             usar_codigos = TRUE) {
  if (is.null(edicion)) edicion <- .ediciones_base()
  llave <- c("edicion", "ind_cod", "region")
  puntajes <- .datos("puntaje", edicion, .pilares, NULL, regiones, usar_codigos)
  valores <- .datos("valor", edicion, .pilares, NULL, regiones, usar_codigos)
  puntajes <- puntajes[puntajes$ind_cod != "GEN" & puntajes$region != "Perú",
                       c(llave, "pilar_cod", "valor")]
  names(puntajes)[names(puntajes) == "valor"] <- "puntaje"
  dplyr::inner_join(puntajes, valores[c(llave, "valor", "unidad")], by = llave)
}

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

# Verificación ------------------------------------------------------------------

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

# Simulación --------------------------------------------------------------------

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
#' @examples
#' \dontrun{
#' simular_puntaje(2025, "Puno", c(SAL2 = 35, INF2 = 70))
#' }
#' @export
simular_puntaje <- function(edicion = NULL, region, cambios, usar_codigos = TRUE) {
  edicion <- .una_edicion(edicion)
  region <- .una_region(region, usar_codigos)
  if (!is.numeric(cambios) || !length(cambios) || anyNA(cambios) ||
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

  puesto <- function(valor, otros) sum(otros > valor + 1e-9, na.rm = TRUE) + 1L
  otros <- function(codigo, indicador) {
    x <- if (indicador) {
      df$puntaje[df$ind_cod == codigo & df$region != region]
    } else {
      gen$valor[gen$pilar_cod == codigo & gen$region != region]
    }
    x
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
  salida <- tibble::tibble(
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
  salida
}

.una_region <- function(region, usar_codigos = TRUE) {
  ejemplo <- "`region` debe ser una sola región, por ejemplo \"Cusco\"."
  if (is.null(region) || length(region) != 1L) stop(ejemplo, call. = FALSE)
  region <- .resolver_regiones(region, usar_codigos)
  if (length(region) != 1L || region == "Perú") stop(ejemplo, call. = FALSE)
  region
}

# Regiones similares --------------------------------------------------------------

#' Regiones con un perfil similar
#'
#' Ordena las regiones por su cercanía a la elegida en los puntajes de los seis
#' pilares. La distancia es la raíz del promedio de las diferencias al cuadrado,
#' en puntos de la escala de 0 a 10. Una distancia de 1 equivale a una diferencia
#' típica de un punto por pilar.
#'
#' @inheritParams parametros
#' @param region Una región, por código o nombre.
#' @param n Número de regiones que se devuelven.
#' @return Un tibble con la distancia y el puntaje de cada pilar. La primera fila
#'   es la región elegida.
#' @examples
#' \dontrun{
#' regiones_similares("Cusco", 2025)
#' }
#' @export
regiones_similares <- function(region, edicion = NULL, n = 5, usar_codigos = TRUE) {
  edicion <- .una_edicion(edicion)
  region <- .una_region(region, usar_codigos)
  df <- .datos("puntaje", edicion, .pilares, "GEN")
  df$columna <- factor(df$pilar_cod, .pilares)
  ancha <- .a_lo_ancho(df)
  puntajes <- as.matrix(ancha[.pilares])
  propio <- puntajes[ancha$region == region, ]
  distancia <- sqrt(rowMeans(sweep(puntajes, 2, propio)^2))
  salida <- tibble::tibble(region = ancha$region,
                           distancia = round(distancia, 2),
                           round(ancha[.pilares], 2))
  utils::head(salida[order(distancia), ], n + 1)
}
