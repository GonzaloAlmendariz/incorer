# Cambio de una región entre dos ediciones ------------------------------------------

# Puntajes de los indicadores que cuadran con el puntaje general. Si los pilares
# publicados no cuadran con él, algún indicador se publicó con otra escala.
.puntajes_coherentes <- function(edicion) {
  if (is.null(.pilares_coherentes(edicion)$ajustado)) .puntaje_y_valor(edicion) else
    .puntajes_una_escala(edicion)
}

#' Aporte de cada pilar e indicador al cambio de una región
#'
#' El puntaje general es el promedio de seis pilares y cada pilar, el promedio de
#' sus indicadores. Por eso el cambio de una región entre dos ediciones se puede
#' repartir de forma exacta entre los indicadores. El reparto es un cálculo propio,
#' no un dato del IPE.
#'
#' `cambio_region()` calcula el reparto y `general_aportes()` lo dibuja.
#'
#' El INCORE incorporó indicadores en algunas ediciones, por ejemplo en 2021. Un
#' indicador nuevo modifica el promedio de su pilar aunque la región no haya
#' cambiado. Ese efecto se separa en la fila "Cambio en la lista de indicadores" de
#' cada pilar, que solo aparece cuando la lista de indicadores con dato es distinta.
#'
#' La columna `situacion` ayuda a leer los aportes iguales a cero:
#'
#' * "Dato repetido": todas las regiones tienen el mismo valor en las dos ediciones,
#'   porque no hubo una medición nueva.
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
#' @seealso [diferencia_regiones()] para comparar dos regiones y
#'   [general_cambio()] para ver el cambio de todas.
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
  if (missing(region)) region <- NULL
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
  repetido <- vapply(x$codigo, function(i) {
    v <- lapply(bases, function(b) b[b$ind_cod == i, ])
    pares <- igual(v[[1]]$valor, v[[2]]$valor[match(v[[1]]$region, v[[2]]$region)])
    isTRUE(all(pares, na.rm = TRUE)) && any(!is.na(pares))
  }, logical(1), USE.NAMES = FALSE)
  limite <- igual(x$a, x$b) & (igual(x$a, 0) | igual(x$a, 10)) & !igual(x$va, x$vb)
  dplyr::case_when(repetido ~ "Dato repetido", limite ~ "Límite de la escala",
                   TRUE ~ NA_character_)
}

#' @rdname cambio_region
#' @export
general_aportes <- function(desde,
                            hasta = NULL,
                            region,
                            pilar = NULL,
                            usar_codigos = TRUE) {

  # ---- Validaciones ----
  ediciones <- .dos_ediciones(desde, hasta)
  if (missing(region)) region <- NULL
  region <- .una_region(region, usar_codigos)

  # ---- Datos: los seis pilares o los indicadores de uno ----
  df <- cambio_region(ediciones[1], ediciones[2], region, usar_codigos)
  if (is.null(pilar)) {
    total <- df[1, ]
    df <- df[df$nivel == "Pilar", ]
    titulo <- paste0("Cambio del puntaje general, ", region)
  } else {
    pilar <- .un_pilar(pilar, usar_codigos)
    if (pilar == "GEN") {
      stop("Para ver los seis pilares se usa `pilar = NULL`.", call. = FALSE)
    }
    total <- df[df$nivel == "Pilar" & df$codigo == pilar, ]
    df <- df[df$nivel == "Indicador" & startsWith(df$codigo, pilar), ]
    titulo <- paste0("Cambio del puntaje general, ", region, ", ",
                     .nombre_pilar(pilar))
  }

  # ---- Rótulos y orden de las barras ----
  # El aporte de un indicador suele ser de milésimas.
  cifra <- function(x, d = 2) {
    sub("^[+-](0\\.0+)$", "\\1", sprintf(paste0("%+.", d, "f"), x))
  }
  df$texto <- cifra(df$aporte, if (is.null(pilar)) 2 else 3)
  df$sentido <- factor(ifelse(df$aporte >= 0, "Aumento", "Reducción"),
                       c("Aumento", "Reducción"))
  df$nombre <- ifelse(is.na(df$situacion), df$nombre,
                      paste0(df$nombre, " (", .minuscula(df$situacion), ")"))
  df$nombre <- stringr::str_wrap(df$nombre, 38)
  df$nombre <- factor(df$nombre, df$nombre[order(df$aporte)])

  # ---- Subtítulo con el cambio total ----
  signo <- cifra(total$aporte)
  subtitulo <- if (is.null(pilar)) {
    sprintf("De %.2f en %d a %.2f en %d: %s puntos", total$puntaje_desde,
            ediciones[1], total$puntaje_hasta, ediciones[2], signo)
  } else {
    sprintf("Este pilar aporta %s puntos al cambio de %d a %d", signo,
            ediciones[1], ediciones[2])
  }
  lados <- c(any(df$aporte < 0), any(df$aporte > 0))

  # ---- Gráfico ----
  ggplot2::ggplot(df, ggplot2::aes(.data$aporte, .data$nombre)) +
    ggplot2::geom_col(ggplot2::aes(fill = .data$sentido), width = 0.62) +
    ggplot2::geom_vline(xintercept = 0, linewidth = 0.4,
                        colour = .color[["tinta2"]]) +
    .g_texto_dentro(
      ggplot2::aes(label = .data$texto,
                   hjust = ifelse(.data$aporte >= 0, -0.25, 1.25)),
      size = 3.3, colour = .color[["tinta"]]
    ) +
    ggplot2::scale_fill_manual(
      values = c(Aumento = .color[["petroleo"]], `Reducción` = .color[["magenta"]]),
      name = NULL, guide = "none"
    ) +
    ggplot2::scale_x_continuous(
      labels = function(x) cifra(x, .decimales_eje(x)),
      expand = ggplot2::expansion(mult = ifelse(lados, 0.14, 0.02))
    ) +
    ggplot2::labs(
      title = .cortar(titulo, 60), subtitle = .cortar(subtitulo),
      x = "Puntos del puntaje general", y = NULL,
      caption = paste(citar_incore(ediciones[2], "nota"),
                      "El reparto es un cálculo propio.")
    ) +
    tema_incore() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

# Partes del informe -----------------------------------------------------------------

.texto_cambio <- function(region, desde, hasta) {
  x <- cambio_region(desde, hasta, region)
  general <- x[1, ]
  lista_nueva <- sum(x$aporte[x$nombre == .lista_distinta])
  x <- x[x$nivel == "Indicador" & x$nombre != .lista_distinta, ]
  # Un aporte menor de media milésima se lee como cero.
  lista <- function(y, signo) {
    y <- y[signo * y$aporte >= 0.0005, ]
    y <- utils::head(y[order(-signo * y$aporte), ], 3)
    .enumerar(paste0(y$nombre, sprintf(" (%+.3f)", y$aporte)))
  }
  frase <- function(verbo, y) {
    if (nzchar(y)) paste0(" Los indicadores que m\u00e1s ", verbo, ": ", y, ".") else ""
  }
  repetidos <- x$nombre[x$situacion %in% "Dato repetido"]
  paste0(
    "El puntaje general de ", region, " pas\u00f3 de ",
    sprintf("%.2f en %d a %.2f en %d.", general$puntaje_desde, desde,
            general$puntaje_hasta, hasta),
    frase("sumaron", lista(x, 1)), frase("restaron", lista(x, -1)),
    "\n\nEl aporte se mide en puntos del puntaje general.",
    if (abs(lista_nueva) >= 0.0005) {
      sprintf(paste(" Los indicadores que entraron o salieron del \u00edndice",
                    "explican %+.3f puntos."), lista_nueva)
    },
    if (length(repetidos)) {
      paste0(" Sin una medici\u00f3n nueva en ", hasta, ": ", .enumerar(repetidos), ".")
    },
    " El reparto es un c\u00e1lculo propio, no del IPE, y no indica la causa del cambio."
  )
}

.enumerar <- function(x) {
  if (length(x) < 2) return(paste(x, collapse = ""))
  # "e" ante el sonido "i", salvo en un diptongo ("y hielo").
  ultimo <- x[length(x)]
  nexo <- if (grepl("^h?[i\u00ed](?!e)", ultimo, ignore.case = TRUE, perl = TRUE)) "e" else "y"
  paste(paste(x[-length(x)], collapse = ", "), nexo, ultimo)
}

.g_aportes_informe <- function(region, desde, hasta) {
  general_aportes(desde, hasta, region) +
    ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL)
}
