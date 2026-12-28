.nivel_brecha <- function(valor, n) {
  valor <- sort(valor, decreasing = TRUE)
  if (length(valor) < 2 * n) return(c(NA_real_, NA_real_))
  c(mean(utils::head(valor, n)), mean(utils::tail(valor, n)))
}

#' Brecha entre las regiones con mayor y menor puntaje
#'
#' `brecha_regiones()` compara en cada edición el puntaje promedio de las `n`
#' regiones más altas con el de las `n` más bajas. La diferencia entre ambos es la
#' brecha. Las regiones de cada grupo pueden cambiar de una edición a otra.
#' `general_brechas()` dibuja su evolución.
#'
#' El INCORE ha agregado indicadores con los años. Para que la brecha no cambie por
#' ese motivo, los puntajes se calculan solo con los indicadores que tienen dato en
#' todas las `ediciones` elegidas y con una misma escala. Por eso pueden diferir de
#' los publicados. Una lista de ediciones más recientes conserva más indicadores.
#'
#' El puntaje de un indicador no pasa de 10. Si las regiones más altas ya están
#' cerca de ese límite, parte de la reducción de la brecha se debe a él.
#'
#' @inheritParams parametros
#' @param pilar Con `NULL`, la brecha del puntaje general y de los seis pilares.
#'   Con un pilar, por código o nombre, la de sus indicadores.
#' @param n Número de regiones de cada grupo, de 1 a 12.
#' @param region Una región que se compara con los dos grupos, por nombre o código.
#'   Con `NULL` no se incluye ninguna.
#' @return `brecha_regiones()` devuelve un tibble con una fila por edición y dato:
#'   el promedio de las regiones más altas en `superior`, el de las más bajas en
#'   `inferior`, la `brecha` y el número de `indicadores` del cálculo. Con `region`
#'   se agregan su `puntaje` y su `distancia` al promedio de las más altas, que es
#'   negativa si lo supera.
#'   `general_brechas()` devuelve un gráfico de ggplot2.
#' @seealso [general_cambio()] para el cambio de cada región.
#' @family cambio
#' @examples
#' \dontrun{
#' brecha_regiones(c(2016, 2025))
#' general_brechas(2016:2025)
#' general_brechas(2018:2025, pilar = "SAL")
#' general_brechas(2016:2025, region = "Puno")
#' }
#' @export
brecha_regiones <- function(ediciones = NULL,
                            pilar = NULL,
                            n = 5,
                            usar_codigos = TRUE,
                            region = NULL) {

  # ---- Validaciones ----
  ediciones <- .varias_ediciones(ediciones, minimo = 2L)
  if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < 1 || n > 12 ||
      n != round(n)) {
    stop("`n` debe ser un número entero de 1 a 12.", call. = FALSE)
  }
  if (!is.null(region)) region <- .una_region(region, usar_codigos)
  # "GEN" equivale a no indicar un pilar, como en las demás funciones.
  if (.pilar_o_general(pilar, usar_codigos) == "GEN") pilar <- NULL

  # ---- Puntaje de cada pilar o de cada indicador ----
  df <- .puntajes_comparables(ediciones) |>
    dplyr::filter(!is.na(.data$puntaje))
  if (is.null(pilar)) {
    pilares <- dplyr::summarise(
      df, puntaje = mean(.data$puntaje),
      indicadores = dplyr::n_distinct(.data$ind_cod),
      .by = c("edicion", "region", "pilar_cod")
    )
    general <- dplyr::summarise(
      pilares, puntaje = mean(.data$puntaje),
      indicadores = sum(.data$indicadores), .by = c("edicion", "region")
    )
    general$pilar_cod <- "GEN"
    df <- dplyr::bind_rows(general, pilares)
    df$codigo <- df$pilar_cod
    orden <- c("GEN", .pilares)
    nombres <- c("Puntaje general", .nombre_pilar(.pilares))
  } else {
    pilar <- .un_pilar(pilar, usar_codigos)
    df    <- dplyr::filter(df, .data$pilar_cod == pilar)
    if (!nrow(df)) {
      stop("Ningún indicador de ", .nombre_pilar(pilar),
           " tiene dato en todas las ediciones elegidas.", call. = FALSE)
    }
    df$codigo <- df$ind_cod
    df$indicadores <- 1L
    orden <- intersect(catalogo_indicadores()$codigo, df$codigo)
    nombres <- .nombre_indicador(orden)
  }

  # ---- Brecha entre los dos grupos ----
  salida <- dplyr::summarise(
    df, superior = .nivel_brecha(.data$puntaje, n)[1],
    inferior = .nivel_brecha(.data$puntaje, n)[2],
    indicadores = max(.data$indicadores), .by = c("codigo", "edicion")
  )
  salida$brecha <- salida$superior - salida$inferior
  salida$nombre <- nombres[match(salida$codigo, orden)]
  salida <- salida[order(match(salida$codigo, orden), salida$edicion), ]
  columnas <- c("codigo", "nombre", "edicion", "superior", "inferior", "brecha",
                "indicadores")

  # ---- Distancia de la región elegida ----
  if (!is.null(region)) {
    propia <- df[df$region == region, ]
    salida$puntaje <- propia$puntaje[match(paste(salida$codigo, salida$edicion),
                                           paste(propia$codigo, propia$edicion))]
    salida$distancia <- salida$superior - salida$puntaje
    columnas <- c(columnas, "puntaje", "distancia")
  }
  tibble::as_tibble(salida[columnas])
}
