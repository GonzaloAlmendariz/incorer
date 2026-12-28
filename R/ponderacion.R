# Peso de los pilares: cuánto depende cada puesto de que los seis pesen lo mismo.

# Puntaje de cada región en los seis pilares. Si un pilar publicado no cuadra con
# el puntaje general, por usar otra escala, se obtiene del general y de los demás.
# Así, con pesos iguales el resultado es el puntaje general publicado.
.pilares_coherentes <- function(edicion) {
  df <- .datos("puntaje", edicion, NULL, "GEN")
  regiones <- catalogo_region()$nombre
  regiones <- regiones[regiones %in% df$region & regiones != "Perú"]
  de <- function(codigo) {
    x <- df[df$pilar_cod == codigo, ]
    x$valor[match(regiones, x$region)]
  }
  puntajes <- vapply(.pilares, de, numeric(length(regiones)))
  general <- de("GEN")
  incompletas <- is.na(general) | !stats::complete.cases(puntajes)
  if (any(incompletas)) {
    stop("Faltan puntajes de pilares en ", edicion, " para ",
         paste(regiones[incompletas], collapse = ", "), ".", call. = FALSE)
  }
  sobra <- general * length(.pilares) - rowSums(puntajes)
  ajustado <- NULL
  if (any(abs(sobra) > 1e-4)) {
    otras <- .otra_escala(.calcular_escala(.puntaje_y_valor()))
    otras <- sub(" .*", "", otras[sub(".* ", "", otras) == edicion])
    dic <- catalogo_indicadores()
    pilar <- unique(dic$pilar_cod[dic$codigo %in% otras])
    if (length(pilar) == 1) {
      puntajes[, pilar] <- puntajes[, pilar] + sobra
      ajustado <- pilar
    }
  }
  rownames(puntajes) <- regiones
  list(puntajes = puntajes, general = general, ajustado = ajustado)
}

.puesto <- function(x) {
  # Los puntajes que solo difieren por el redondeo de la máquina empatan.
  vapply(x, function(v) sum(x > v + 1e-9) + 1L, integer(1), USE.NAMES = FALSE)
}

.pesos_pilares <- function(pesos) {
  ejemplo <- "`pesos` debe ser un vector con nombres, por ejemplo c(EDU = 2, SAL = 2)."
  if (!is.numeric(pesos) || !length(pesos) || is.null(names(pesos)) ||
      any(!nzchar(names(pesos))) || any(!is.finite(pesos))) {
    stop(ejemplo, call. = FALSE)
  }
  codigos <- vapply(names(pesos), .un_pilar, character(1), USE.NAMES = FALSE)
  if (anyDuplicated(codigos)) {
    stop("`pesos` tiene un pilar repetido.", call. = FALSE)
  }
  if (any(pesos < 0)) stop("Los pesos no pueden ser negativos.", call. = FALSE)
  todos <- stats::setNames(rep(1, length(.pilares)), .pilares)
  todos[codigos] <- pesos
  if (sum(todos) == 0) {
    stop("Al menos un pilar debe tener un peso mayor que 0.", call. = FALSE)
  }
  todos
}

#' Puntaje general con otros pesos para los pilares
#'
#' En el INCORE los seis pilares pesan lo mismo. `ponderar_pilares()` calcula el
#' puntaje general y el puesto de cada región con otros pesos. El resultado es un
#' ejercicio propio y no un dato del IPE.
#'
#' @inheritParams parametros
#' @param pesos Vector con el peso de los pilares, por código o nombre, por
#'   ejemplo `c(EDU = 2, SAL = 2)`. Los pilares que no se indican pesan 1. Solo
#'   importa la proporción entre los pesos.
#' @return Un tibble con el puntaje y el puesto publicados, los que se obtienen
#'   con los nuevos pesos y los puestos que gana o pierde cada región, en
#'   `cambio`. Las regiones van de mayor a menor puntaje.
#' @seealso [rango_puestos()] para conocer el rango de puestos de cada región.
#' @examples
#' \dontrun{
#' ponderar_pilares(2025, c(EDU = 2, SAL = 2))
#'
#' # Sin el pilar Entorno económico
#' ponderar_pilares(2025, c(ECO = 0))
#' }
#' @export
ponderar_pilares <- function(edicion = NULL, pesos) {
  edicion <- .una_edicion(edicion)
  pesos <- .pesos_pilares(pesos)
  x <- .pilares_coherentes(edicion)
  puntaje <- as.numeric(x$puntajes %*% (pesos / sum(pesos)))
  salida <- tibble::tibble(
    region = rownames(x$puntajes),
    puntaje_publicado = x$general,
    puntaje = puntaje,
    puesto_publicado = .puesto(x$general),
    puesto = .puesto(puntaje)
  )
  salida$cambio <- salida$puesto_publicado - salida$puesto
  salida[order(-salida$puntaje), ]
}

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

#' @rdname rango_puestos
#' @export
general_ponderacion <- function(edicion = NULL,
                                variacion = 0.5,
                                resaltar = NULL,
                                usar_codigos = TRUE) {
  edicion <- .una_edicion(edicion)
  df <- rango_puestos(edicion, variacion)
  peso <- function(x) format(round(x, 2), nsmall = 0, trim = TRUE)
  .g_rangos(
    df, .resaltadas(resaltar, df$region, usar_codigos),
    titulo = "Puesto según el peso de los pilares",
    subtitulo = paste0(
      "Punto: puesto publicado, INCORE ", edicion,
      ". Franja: puestos que alcanza si cada pilar pesa ", peso(1 - variacion),
      ", 1 o ", peso(1 + variacion)
    )
  )
}

# Una franja por región, del mejor puesto al más bajo, con el puesto publicado.
.g_rangos <- function(df, resaltadas, titulo, subtitulo) {

  # ---- Orden y rótulos ----
  df$frente <- df$region %in% resaltadas
  df$region <- factor(df$region, rev(df$region))
  df$texto <- ifelse(df$puesto_mejor == df$puesto_menor,
                     as.character(df$puesto),
                     paste(df$puesto_mejor, "a", df$puesto_menor))
  letra <- ifelse(df$frente, "bold", "plain")
  total <- nrow(df)

  # ---- Gráfico ----
  ggplot2::ggplot(df, ggplot2::aes(y = .data$region)) +
    .en_su_fila(ggplot2::geom_segment(
      ggplot2::aes(x = .data$puesto_mejor, xend = .data$puesto_menor,
                   yend = .data$region, colour = .data$frente),
      linewidth = 3.6, lineend = "round"
    ), total) +
    .en_su_fila(ggplot2::geom_point(
      ggplot2::aes(.data$puesto, fill = .data$frente), shape = 21, size = 3.4,
      colour = "white", stroke = 0.8
    ), total) +
    .g_texto_dentro(ggplot2::aes(total + 3.4, label = .data$texto), hjust = 1,
                    size = 3.3, fontface = letra, colour = .color[["tinta"]]) +
    ggplot2::scale_colour_manual(
      values = c(`FALSE` = .color[["claro"]], `TRUE` = "#E3B3C7"),
      guide = "none"
    ) +
    ggplot2::scale_fill_manual(
      values = c(`FALSE` = .color[["oscuro"]], `TRUE` = .color[["magenta"]]),
      guide = "none"
    ) +
    ggplot2::scale_x_continuous(
      breaks = unique(c(1, seq(5, total, 5))),
      limits = c(0.5, total + 3.6),
      expand = ggplot2::expansion(add = c(0.2, 0))
    ) +
    ggplot2::labs(
      title = titulo,
      subtitle = .cortar(subtitulo),
      x = "Puesto", y = NULL,
      caption = paste0(.fuente_ipe(), " El rango de puestos es un cálculo propio.")
    ) +
    tema_incore() +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_text(hjust = 0)
    )
}

# Rango de una región en palabras y su gráfico, para informe_region().
.texto_rango <- function(region, edicion, variacion = 0.5) {
  x <- rango_puestos(edicion, variacion)
  x <- x[x$region == region, ]
  pesos <- paste0("Si cada pilar pesara ", 1 - variacion, ", 1 o ",
                  1 + variacion, ", ")
  if (x$puesto_mejor == x$puesto_menor) {
    return(paste0(pesos, region, " mantendría el puesto ", x$puesto,
                  " en todas las combinaciones."))
  }
  paste0(pesos, "el puesto de ", region, " iría del ", x$puesto_mejor, " al ",
         x$puesto_menor, ". Conserva el puesto ", x$puesto, " en ",
         round(100 * x$conserva), "% de las combinaciones.")
}

.g_rango_informe <- function(region, edicion, ancho = NULL) {
  g <- general_ponderacion(edicion, resaltar = region) +
    ggplot2::labs(title = NULL, caption = NULL)
  if (is.null(ancho)) return(g)
  subtitulo <- sub(" o ", " o\u00a0", gsub("\\s+", " ", g$labels$subtitle))
  g + ggplot2::labs(subtitle = .cortar(subtitulo, ancho))
}
