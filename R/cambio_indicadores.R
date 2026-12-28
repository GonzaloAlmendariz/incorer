#' Cambio de cada indicador en el conjunto de las regiones
#'
#' Indica qué indicadores explican el cambio del promedio de las regiones entre dos
#' ediciones, y en cuántas regiones subió o bajó el puntaje de cada uno. Sirve para saber
#' si un aumento es general o se debe a pocos indicadores.
#'
#' El promedio es simple: cada región pesa lo mismo, sin importar su población. El
#' reparto es el de [cambio_region()], promediado entre las regiones. Es un cálculo
#' propio, no un dato del IPE, y no indica la causa del cambio.
#'
#' @inheritParams cambio
#' @inheritParams parametros
#' @return Un tibble con una fila por indicador, del mayor al menor aporte.
#'   `puntaje_desde` y `puntaje_hasta` son los promedios de las regiones, de 0 a 10,
#'   `cambio`, su diferencia, y `aporte`, los puntos que explica del cambio del puntaje
#'   general promedio. `suben`, `bajan` e `iguales` cuentan regiones. `situacion` señala
#'   los indicadores en los que todas las regiones repiten el valor anterior. Los aportes
#'   suman el cambio del puntaje general promedio.
#' @seealso [cambio_region()] para una sola región.
#' @family cambio
#' @examples
#' \dontrun{
#' cambio_indicadores(2024, 2025)
#'
#' # Solo las regiones de la sierra
#' cambio_indicadores(2021, 2025, regiones = "gr_sierra")
#' }
#' @export
cambio_indicadores <- function(desde,
                               hasta = NULL,
                               regiones = "ALL",
                               usar_codigos = TRUE) {

  # ---- Validaciones ----
  ediciones <- .dos_ediciones(desde, hasta)
  regiones  <- resolver_regiones_grupos(regiones, usar_codigos)
  if (identical(regiones, "ALL")) regiones <- catalogo_region()$nombre
  regiones  <- setdiff(regiones, "Perú")

  # ---- Puntaje de cada región e indicador en las dos ediciones ----
  bases <- lapply(ediciones, .puntajes_coherentes)
  df <- dplyr::full_join(
    dplyr::select(bases[[1]], "region", "ind_cod", a = "puntaje"),
    dplyr::select(bases[[2]], "region", "ind_cod", b = "puntaje"),
    by = c("region", "ind_cod")
  ) |>
    dplyr::filter(.data$region %in% regiones) |>
    dplyr::filter(!is.na(.data$a) | !is.na(.data$b)) |>
    dplyr::mutate(pilar  = substr(.data$ind_cod, 1, 3),
                  cambio = .data$b - .data$a)

  # ---- Aporte de cada indicador al puntaje general de su región ----
  pilares <- length(unique(df$pilar))
  df <- df |>
    dplyr::mutate(
      aporte = .data$cambio / sum(!is.na(.data$cambio)) / pilares,
      total  = (mean(.data$b, na.rm = TRUE) - mean(.data$a, na.rm = TRUE)) / pilares,
      .by    = c("region", "pilar")
    )

  # ---- Promedio de las regiones ----
  n <- length(unique(df$region))
  salida <- df |>
    dplyr::filter(!is.na(.data$cambio)) |>
    dplyr::summarise(
      puntaje_desde = mean(.data$a),
      puntaje_hasta = mean(.data$b),
      cambio        = mean(.data$cambio),
      aporte        = sum(.data$aporte) / n,
      suben         = sum(.data$b - .data$a > 1e-9),
      bajan         = sum(.data$b - .data$a < -1e-9),
      iguales       = dplyr::n() - .data$suben - .data$bajan,
      .by           = c("ind_cod", "pilar")
    ) |>
    dplyr::mutate(
      nombre    = .nombre_indicador(.data$ind_cod),
      pilar     = .nombre_pilar(.data$pilar),
      situacion = ifelse(.repetido(.data$ind_cod, bases), "Dato repetido",
                         NA_character_)
    ) |>
    dplyr::select(codigo = "ind_cod", "nombre", "pilar", "puntaje_desde",
                  "puntaje_hasta", "cambio", "aporte", "suben", "bajan", "iguales",
                  "situacion") |>
    dplyr::arrange(dplyr::desc(.data$aporte))

  # ---- Efecto de los indicadores que entraron o salieron ----
  total <- df |>
    dplyr::summarise(total = .data$total[1], .by = c("region", "pilar"))
  resto <- sum(total$total) / n - sum(salida$aporte)
  if (anyNA(df$cambio)) {
    salida <- dplyr::bind_rows(salida, tibble::tibble(
      codigo = NA_character_, nombre = .lista_distinta, aporte = resto
    ))
  }
  tibble::as_tibble(salida)
}
