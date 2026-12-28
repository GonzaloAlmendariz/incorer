# Brecha entre regiones: diferencia entre los puntajes más altos y los más bajos.

# Puntajes con una sola escala por indicador. En dos ediciones, un indicador se
# publicó con otra escala y su puntaje se calcula aquí con la habitual.
.puntajes_una_escala <- function(ediciones) {
  todas <- .puntaje_y_valor()
  escala <- .calcular_escala(todas)
  otras <- .otra_escala(escala)
  df <- todas[todas$edicion %in% ediciones, ]
  ajustar <- paste(df$ind_cod, df$edicion) %in% otras
  if (any(ajustar)) {
    habitual <- escala[!paste(escala$ind_cod, escala$edicion) %in% otras, ]
    habitual <- habitual[order(-habitual$edicion), ]
    i <- match(df$ind_cod[ajustar], habitual$ind_cod)
    df$puntaje[ajustar] <- .a_puntaje(df$valor[ajustar], habitual$origen[i],
                                      habitual$pendiente[i])
  }
  df
}

# Puntaje de los indicadores con dato en todas las ediciones y con una sola escala.
# Un pilar puede cambiar solo porque se le agrega un indicador, y un indicador,
# porque cambia su escala. Aquí se evitan los dos efectos.
.puntajes_comparables <- function(ediciones) {
  df <- .puntajes_una_escala(ediciones)
  con_dato <- unique(df[!is.na(df$puntaje), c("ind_cod", "edicion")])
  veces <- table(con_dato$ind_cod)
  completos <- names(veces)[veces == length(ediciones)]
  if (!length(completos)) {
    stop("Ningún indicador tiene dato en todas las ediciones elegidas.",
         call. = FALSE)
  }
  df[df$ind_cod %in% completos, ]
}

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

#' @rdname brecha_regiones
#' @export
general_brechas <- function(ediciones = NULL,
                            pilar = NULL,
                            n = 5,
                            usar_codigos = TRUE,
                            region = NULL) {
  .g_brechas(ediciones, pilar, n, usar_codigos, region)
}

.g_brechas <- function(ediciones, pilar = NULL, n = 5, usar_codigos = TRUE,
                       region = NULL, columnas = 3) {

  # ---- Datos ----
  if (.pilar_o_general(pilar, usar_codigos) == "GEN") pilar <- NULL
  df <- brecha_regiones(ediciones, pilar, n, usar_codigos, region)
  if (!is.null(region)) region <- .una_region(region, usar_codigos)
  ediciones <- sort(unique(df$edicion))
  if (is.null(pilar)) {
    usados <- df$indicadores[df$codigo == "GEN"][1]
    titulo <- "Brecha entre regiones"
    df <- df[df$codigo != "GEN" | length(unique(df$codigo)) == 1, ]
  } else {
    usados <- length(unique(df$codigo))
    titulo <- paste0(.nombre_pilar(.un_pilar(pilar, usar_codigos)),
                     ", brecha entre regiones")
  }
  df <- df[!is.na(df$brecha), ]

  # ---- Lugar de los números de la primera y la última edición ----
  extremo <- df[df$edicion %in% range(ediciones), ]
  extremo$lado <- ifelse(extremo$edicion == min(ediciones), 0, 1)
  # Cada número se escribe por fuera de la franja, también si la línea sube o baja
  # hacia la edición vecina.
  vecina <- c(ediciones[2], ediciones[length(ediciones) - 1])
  otro <- match(
    paste(extremo$codigo, ifelse(extremo$lado == 0, vecina[1], vecina[2])),
    paste(df$codigo, df$edicion)
  )
  extremo$y_superior <- pmax(extremo$superior, df$superior[otro], na.rm = TRUE)
  extremo$y_inferior <- pmin(extremo$inferior, df$inferior[otro], na.rm = TRUE)
  if (!is.null(region)) {
    # La línea de la región no cruza un número que esté a su lado.
    for (propio in list(extremo$puntaje, df$puntaje[otro])) {
      sobre <- which(propio > extremo$y_superior & propio < extremo$y_superior + 1.6)
      extremo$y_superior[sobre] <- propio[sobre]
      bajo <- which(propio < extremo$y_inferior & propio > extremo$y_inferior - 1.6)
      extremo$y_inferior[bajo] <- propio[bajo]
    }
  }

  # ---- Rótulos de los paneles ----
  cambio <- vapply(split(extremo, extremo$codigo), function(x) {
    x <- x[order(x$edicion), ]
    paste0("Brecha: ", paste(sprintf("%.2f", x$brecha), "en", x$edicion,
                             collapse = ", "))
  }, character(1))
  df$panel <- factor(df$codigo, unique(df$codigo))
  extremo$panel <- factor(extremo$codigo, levels(df$panel))
  textos <- data.frame(panel = factor(levels(df$panel), levels(df$panel)),
                       texto = unname(cambio[levels(df$panel)]))
  nombres <- stats::setNames(
    stringr::str_wrap(df$nombre[match(levels(df$panel), df$codigo)], 34),
    levels(df$panel)
  )

  # ---- Eje y leyenda ----
  marcas <- if (length(ediciones) > 5) {
    unique(c(min(ediciones), ediciones[ceiling(length(ediciones) / 2)],
             max(ediciones)))
  } else {
    ediciones
  }
  leyenda <- if (n == 1) {
    c("Región con mayor puntaje", "Región con menor puntaje")
  } else {
    paste("Las", n, "con", c("mayor", "menor"), "puntaje")
  }
  linea_region <- if (!is.null(region)) {
    ggplot2::geom_line(ggplot2::aes(y = .data$puntaje, colour = "region"),
                       linewidth = 0.8, linetype = "42", na.rm = TRUE)
  }
  numero <- function(columna, ajuste) {
    .g_texto_escala(
      data = extremo,
      ggplot2::aes(.data$edicion, .data[[paste0("y_", columna)]],
                   label = sprintf("%.1f", .data[[columna]]),
                   hjust = .data$lado), vjust = ajuste,
      size = 3, colour = .color[["tinta"]], pulgadas = 0.9
    )
  }

  # ---- Gráfico ----
  ggplot2::ggplot(df, ggplot2::aes(.data$edicion)) +
    ggplot2::geom_ribbon(
      ggplot2::aes(ymin = .data$inferior, ymax = .data$superior),
      fill = .color[["claro"]], alpha = 0.6
    ) +
    ggplot2::geom_line(ggplot2::aes(y = .data$superior,
                                    colour = "superior"), linewidth = 1) +
    ggplot2::geom_line(ggplot2::aes(y = .data$inferior,
                                    colour = "inferior"), linewidth = 1) +
    linea_region +
    numero("superior", -0.7) + numero("inferior", 1.6) +
    .g_texto_panel(data = textos,
                   ggplot2::aes(-Inf, Inf, label = .data$texto), hjust = 0,
                   vjust = -0.5, size = 3.1, colour = .color[["tinta2"]]) +
    ggplot2::facet_wrap(~panel, ncol = columnas,
                        labeller = ggplot2::as_labeller(nombres)) +
    ggplot2::scale_colour_manual(
      values = c(superior = .color[["oscuro"]], region = .color[["tinta"]],
                 inferior = .color[["magenta"]]),
      breaks = c("superior", if (!is.null(region)) "region", "inferior"),
      labels = append(leyenda, region, 1), name = NULL
    ) +
    ggplot2::scale_x_continuous(breaks = marcas,
                                expand = ggplot2::expansion(mult = 0.06)) +
    ggplot2::scale_y_continuous(limits = c(0, 10), breaks = seq(0, 10, 2),
                                expand = ggplot2::expansion(mult = c(0.1, 0.12))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = titulo,
      subtitle = .cortar(paste0(if (n == 1) "Puntaje de 0 a 10, " else
                                  "Puntaje promedio, de 0 a 10, ",
                                if (length(ediciones) == 2) {
                                  paste("ediciones", ediciones[1], "y", ediciones[2])
                                } else {
                                  .con_edicion(ediciones)
                                })),
      x = NULL, y = NULL,
      caption = .cortar(paste0(
        .fuente_ipe(), " Cálculo propio con los ", usados,
        " indicadores que tienen dato en todas las ediciones."
      ), 110)
    ) +
    tema_incore() +
    ggplot2::theme(
      legend.key.width = if (!is.null(region)) ggplot2::unit(26, "pt"),
      panel.spacing.y = ggplot2::unit(16, "pt"),
      panel.spacing.x = ggplot2::unit(18, "pt"),
      strip.text = ggplot2::element_text(margin = ggplot2::margin(4, 0, 17, 0))
    )
}

# Distancia de una región al grupo opuesto, para el informe. Una región que ya está
# entre las cinco de mayor puntaje se compara con las cinco de menor puntaje.
.texto_brecha <- function(region, ediciones) {
  x <- brecha_regiones(ediciones, region = region)
  x <- x[x$codigo == "GEN", ]
  x <- x[c(1, nrow(x)), ]
  df <- .puntajes_comparables(ediciones)
  df <- df[df$edicion == x$edicion[2] & !is.na(df$puntaje), ]
  general <- rowMeans(tapply(df$puntaje, list(df$region, df$pilar_cod), mean),
                      na.rm = TRUE)
  entre_altas <- region %in% names(sort(general, decreasing = TRUE))[1:5]
  distancia <- if (entre_altas) x$puntaje - x$inferior else x$distancia
  texto <- paste0(
    "En ", x$edicion[2], ", ", region,
    if (entre_altas) {
      " est\u00e1 entre las cinco regiones con mayor puntaje y supera en "
    } else {
      " tiene "
    },
    sprintf("%.2f", distancia[2]),
    if (entre_altas) {
      " puntos el promedio de las cinco con menor puntaje."
    } else {
      " puntos menos que el promedio de las cinco regiones con mayor puntaje."
    }
  )
  if (!is.na(distancia[1])) {
    texto <- paste0(
      texto, " En ", x$edicion[1], " la diferencia era de ",
      sprintf("%.2f", abs(distancia[1])), " puntos",
      if (distancia[1] < 0) " en sentido contrario", "."
    )
  }
  paste0(texto, " Los puntajes se calculan con los ", x$indicadores[2],
         " indicadores que tienen dato en todas las ediciones, por lo que pueden ",
         "diferir de los publicados. Es un c\u00e1lculo propio, no del IPE.")
}

.g_brecha_informe <- function(region, ediciones, columnas = 3) {
  g <- .g_brechas(ediciones, region = region, columnas = columnas) +
    ggplot2::labs(title = NULL, caption = NULL)
  if (columnas > 2) return(g)
  g + ggplot2::guides(colour = ggplot2::guide_legend(nrow = 2))
}
