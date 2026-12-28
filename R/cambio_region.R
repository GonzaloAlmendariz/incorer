#' Aporte de cada pilar e indicador al cambio de una región
#'
#' El puntaje general es el promedio de seis pilares y cada pilar, el promedio de
#' sus indicadores. Por eso el cambio de una región entre dos ediciones se puede
#' repartir de forma exacta entre los indicadores. El reparto es un cálculo propio,
#' no un dato del IPE.
#'
#' `cambio_region()` calcula el reparto y `general_aportes()` lo dibuja.
#'
#' Algunos indicadores no tienen dato en las primeras ediciones de la base. Cuando uno
#' se suma, modifica el promedio de su pilar aunque la región no haya
#' cambiado. Ese efecto se separa en la fila "Cambio en la lista de indicadores" de
#' cada pilar, que solo aparece cuando la lista de indicadores con dato es distinta.
#'
#' La columna `situacion` ayuda a leer los aportes, sobre todo los iguales a cero:
#'
#' * "Dato repetido": todas las regiones tienen el mismo valor en las dos ediciones,
#'   porque no hubo una medición nueva. El aporte es cero si el puntaje tampoco cambió.
#' * "Límite de la escala": el valor cambió, pero el puntaje ya estaba en 0 o en 10.
#'
#' Un aporte describe cómo se forma el índice. No indica la causa del cambio.
#'
#' @inheritParams cambio
#' @inheritParams parametros
#' @param region Región, por código o nombre.
#' @param pilar En `general_aportes()`, con `NULL` se dibujan los seis pilares y con
#'   un pilar, por código o nombre, sus indicadores.
#' @return `cambio_region()` devuelve un tibble con una fila para el puntaje
#'   general, una por pilar y una por indicador. `puntaje_desde` y `puntaje_hasta`
#'   son los puntajes de 0 a 10, `valor_desde` y `valor_hasta`, los valores en su
#'   unidad original, y `aporte`, los puntos del puntaje general que explica cada
#'   fila. Los aportes de los pilares suman el cambio total y los de sus
#'   indicadores, el aporte del pilar. `general_aportes()` devuelve un gráfico de
#'   ggplot2.
#' @seealso [diferencia_regiones()] para comparar dos regiones, [general_cambio()] para
#'   ver el cambio de todas y [cambio_indicadores()] para el conjunto de las regiones.
#' @family cambio
#' @examples
#' \dontrun{
#' x <- cambio_region(2024, 2025, "Puno")
#'
#' # Los indicadores que más redujeron el puntaje
#' x <- x[x$nivel == "Indicador", ]
#' head(x[order(x$aporte), ])
#'
#' general_aportes(2024, 2025, "Puno")
#' general_aportes(2024, 2025, "Puno", pilar = "INS")
#' }
#' @export
cambio_region <- function(desde,
                          hasta = NULL,
                          region,
                          usar_codigos = TRUE) {

  # ---- Validaciones ----
  ediciones <- .dos_ediciones(desde, hasta)
  region <- .una_region(region, usar_codigos)

  # ---- Puntaje y valor de cada indicador en las dos ediciones ----
  codigos <- setdiff(catalogo_indicadores()$codigo, "GEN")
  bases <- lapply(ediciones, .puntajes_coherentes)
  de <- function(k, columna) {
    x <- bases[[k]][bases[[k]]$region == region, ]
    x[[columna]][match(codigos, x$ind_cod)]
  }
  ind <- tibble::tibble(
    codigo = codigos, pilar = substr(codigos, 1, 3),
    a = de(1, "puntaje"), b = de(2, "puntaje"),
    va = de(1, "valor"), vb = de(2, "valor")
  )
  ind <- ind[!is.na(ind$a) | !is.na(ind$b), ]
  comun <- !is.na(ind$a) & !is.na(ind$b)

  # ---- Aporte de los indicadores y de su pilar ----
  pilares <- intersect(.pilares, ind$pilar)
  partes <- lapply(pilares, function(p) {
    x <- ind[ind$pilar == p, ]
    ambos <- x[comun[ind$pilar == p], ]
    a <- mean(x$a, na.rm = TRUE)
    b <- mean(x$b, na.rm = TRUE)
    if (is.nan(a) || is.nan(b)) {
      stop("El pilar ", .nombre_pilar(p), " no tiene dato de ", region, " en ",
           ediciones[if (is.nan(a)) 1 else 2], ".", call. = FALSE)
    }
    total <- (b - a) / length(pilares)
    ambos$aporte <- (ambos$b - ambos$a) / nrow(ambos) / length(pilares)
    ambos$situacion <- .situacion_cambio(ambos, bases)
    filas <- tibble::tibble(nivel = "Indicador", codigo = ambos$codigo,
                            nombre = .nombre_indicador(ambos$codigo),
                            ambos[c("a", "b", "va", "vb", "aporte", "situacion")])
    if (nrow(ambos) < nrow(x)) {
      filas <- rbind(filas, tibble::tibble(
        nivel = "Indicador", codigo = p, nombre = .lista_distinta,
        a = NA_real_, b = NA_real_, va = NA_real_, vb = NA_real_,
        aporte = total - sum(ambos$aporte), situacion = NA_character_
      ))
    }
    list(pilar = tibble::tibble(
      nivel = "Pilar", codigo = p, nombre = .nombre_pilar(p), a = a, b = b,
      va = NA_real_, vb = NA_real_, aporte = total, situacion = NA_character_
    ), filas = filas)
  })

  # ---- Resultado ----
  por_pilar <- do.call(rbind, lapply(partes, `[[`, "pilar"))
  general <- tibble::tibble(
    nivel = "General", codigo = "GEN", nombre = .nombre_pilar("GEN"),
    a = mean(por_pilar$a), b = mean(por_pilar$b), va = NA_real_, vb = NA_real_,
    aporte = mean(por_pilar$b) - mean(por_pilar$a), situacion = NA_character_
  )
  salida <- rbind(general, por_pilar, do.call(rbind, lapply(partes, `[[`, "filas")))
  names(salida)[4:7] <- c("puntaje_desde", "puntaje_hasta", "valor_desde",
                          "valor_hasta")
  salida[c(1:7, 8, 9)]
}

.lista_distinta <- "Cambio en la lista de indicadores"

.situacion_cambio <- function(x, bases) {
  igual <- function(a, b) abs(a - b) < 1e-9
  repetido <- .repetido(x$codigo, bases)
  limite <- igual(x$a, x$b) & (igual(x$a, 0) | igual(x$a, 10)) & !igual(x$va, x$vb)
  dplyr::case_when(repetido ~ "Dato repetido", limite ~ "Límite de la escala",
                   TRUE ~ NA_character_)
}

# Indicadores en los que todas las regiones tienen el mismo valor en las dos ediciones.
.repetido <- function(codigos, bases) {
  vapply(codigos, function(i) {
    v <- lapply(bases, function(b) b[b$ind_cod == i, ])
    pares <- abs(v[[1]]$valor - v[[2]]$valor[match(v[[1]]$region, v[[2]]$region)]) < 1e-9
    isTRUE(all(pares, na.rm = TRUE)) && any(!is.na(pares))
  }, logical(1), USE.NAMES = FALSE)
}
