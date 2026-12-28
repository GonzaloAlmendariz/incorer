# Diferencia entre dos regiones ---------------------------------------------------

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

#' @rdname diferencia_regiones
#' @export
general_diferencia <- function(edicion = NULL,
                               region,
                               otra,
                               pilar = NULL,
                               usar_codigos = TRUE) {

  # ---- Validaciones ----
  edicion <- .una_edicion(edicion)
  nombres <- c(.una_region(region, usar_codigos), .una_region(otra, usar_codigos))

  # ---- Datos: los seis pilares o los indicadores de uno ----
  df <- diferencia_regiones(edicion, region, otra, usar_codigos)
  if (is.null(pilar)) {
    total <- df$aporte[1]
    df <- df[df$nivel == "Pilar", ]
    titulo <- "Diferencia del puntaje general"
  } else {
    pilar <- .un_pilar(pilar, usar_codigos)
    if (pilar == "GEN") {
      stop("Para ver los seis pilares se usa `pilar = NULL`.", call. = FALSE)
    }
    total <- df$aporte[df$codigo == pilar]
    df <- df[df$nivel == "Indicador" & startsWith(df$codigo, pilar), ]
    titulo <- paste0("Diferencia del puntaje general, ", .nombre_pilar(pilar))
  }

  # ---- Color y orden de las barras ----
  df$favor <- factor(ifelse(df$aporte >= 0, nombres[1], nombres[2]), nombres)
  # La leyenda y el eje central solo hacen falta si los aportes favorecen a las dos.
  ambas <- length(unique(df$favor)) == 2
  if (!ambas) df$aporte <- abs(df$aporte)
  df$nombre <- stringr::str_wrap(df$nombre, 34)
  df$nombre <- factor(df$nombre, df$nombre[order(df$aporte)])

  # ---- Resumen para el subtítulo ----
  mayor  <- if (total >= 0) nombres else rev(nombres)
  puntos <- sprintf("%.2f", abs(total))
  resumen <- if (abs(total) < 0.005) {
    paste(nombres[1], "y", nombres[2], "tienen el mismo puntaje",
          if (!is.null(pilar)) "en este pilar")
  } else if (is.null(pilar)) {
    paste(mayor[1], "tiene", puntos, "puntos más que", mayor[2])
  } else {
    paste("Este pilar aporta", puntos, "puntos a favor de", mayor[1],
          "frente a", mayor[2])
  }

  # ---- Gráfico ----
  ggplot2::ggplot(df, ggplot2::aes(.data$aporte, .data$nombre)) +
    ggplot2::geom_col(ggplot2::aes(fill = .data$favor), width = 0.62) +
    ggplot2::geom_vline(xintercept = 0, linewidth = 0.4,
                        colour = .color[["tinta2"]]) +
    .g_texto_dentro(
      ggplot2::aes(label = sprintf("%.2f", abs(.data$aporte)),
                   hjust = ifelse(.data$aporte >= 0, -0.25, 1.25)),
      size = 3.3, colour = .color[["tinta"]]
    ) +
    ggplot2::scale_fill_manual(
      values = stats::setNames(.color[c("magenta", "azul")], nombres),
      labels = function(x) paste("A favor de", x), name = NULL,
      guide = if (ambas) "legend" else "none"
    ) +
    ggplot2::scale_x_continuous(
      labels = function(x) sprintf("%.*f", .decimales_eje(x), abs(x)),
      expand = ggplot2::expansion(mult = c(if (ambas) 0.12 else 0, 0.12))
    ) +
    ggplot2::labs(
      title = .cortar(titulo, 60),
      subtitle = .cortar(paste0(trimws(resumen), ", INCORE ", edicion)),
      x = "Puntos del puntaje general", y = NULL,
      caption = paste(citar_incore(edicion, "nota"),
                      "El reparto es un cálculo propio.")
    ) +
    tema_incore() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}
