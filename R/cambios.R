.g_cambio <- function(df, ediciones, titulo, subtitulo, nota, eje, unidad,
                      sentido = 1, limites = NULL, resaltar = NULL,
                      usar_codigos = TRUE) {
  tabla <- tidyr::pivot_wider(df[c("region", "edicion", "valor")],
                              names_from = "edicion", values_from = "valor")
  names(tabla) <- c("region", "inicio", "fin")[
    match(names(tabla), c("region", ediciones))
  ]
  sin_dato <- is.na(tabla$inicio) | is.na(tabla$fin)
  if (all(sin_dato)) {
    stop("Ninguna región tiene dato en las dos ediciones.", call. = FALSE)
  }
  if (any(sin_dato)) {
    message("Sin dato en alguna de las dos ediciones: ",
            paste(tabla$region[sin_dato], collapse = ", "), ".")
  }
  tabla <- tabla[!sin_dato, ]
  tabla$cambio <- tabla$fin - tabla$inicio
  tabla$region <- stats::reorder(tabla$region, tabla$cambio * sentido)
  decimales <- if (.tipo_unidad(unidad) %in% c("porcentaje", "puntos",
                                              "centavos", "horas")) 1 else 2
  tabla$texto <- sprintf(paste0("%+.", decimales, "f"), tabla$cambio)
  tabla$texto <- sub("^[+-](0\\.?0*)$", "\\1", tabla$texto)
  # Un cambio que se escribe como cero no se pinta como mejora ni retroceso.
  tabla$efecto <- factor(
    dplyr::case_when(!grepl("^[+-]", tabla$texto) ~ "Sin cambio",
                     tabla$cambio * sentido > 0 ~ "Mejora",
                     TRUE ~ "Retroceso"),
    c("Mejora", "Sin cambio", "Retroceso")
  )
  if (!is.null(limites)) {
    limites <- .limites_puntaje(c(tabla$inicio, tabla$fin), aire = 0.2)
  }
  tabla$borde <- pmax(tabla$inicio, tabla$fin)
  resaltadas <- .resaltadas(resaltar, levels(tabla$region), usar_codigos)
  tabla$frente <- !length(resaltadas) | tabla$region %in% resaltadas
  colores <- c(Mejora = .color[["petroleo"]], `Sin cambio` = .color[["tinta2"]],
               Retroceso = .color[["magenta"]])

  ggplot2::ggplot(tabla, ggplot2::aes(y = .data$region,
                                      colour = .data$efecto)) +
    ggplot2::geom_segment(
      ggplot2::aes(x = .data$inicio, xend = .data$fin, yend = .data$region),
      linewidth = 1.1, alpha = .opacidad(tabla$frente)
    ) +
    ggplot2::geom_point(ggplot2::aes(.data$inicio), size = 2.6, shape = 21,
                        fill = "white", stroke = 1,
                        alpha = .opacidad(tabla$frente)) +
    ggplot2::geom_point(ggplot2::aes(.data$fin), size = 3.4,
                        alpha = .opacidad(tabla$frente)) +
    .g_texto_dentro(
      ggplot2::aes(.data$borde, label = .data$texto,
                   fontface = .letra_resaltada(.data$region, resaltadas)),
      hjust = -0.4,
      size = 3.2, colour = .color[["tinta"]], show.legend = FALSE
    ) +
    ggplot2::scale_colour_manual(values = colores, name = NULL,
                                 drop = TRUE) +
    ggplot2::scale_x_continuous(
      limits = limites,
      breaks = if (is.null(limites)) ggplot2::waiver() else
        .marcas_puntaje(limites),
      labels = .marca_eje,
      expand = ggplot2::expansion(mult = c(0.03, 0.1))
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = .cortar(titulo, 60),
      subtitle = .cortar(paste0(
        subtitulo, ". Círculo\u00a0vacío:\u00a0", ediciones[1],
        ". Círculo\u00a0lleno:\u00a0", ediciones[2]
      )),
      x = eje, y = NULL, caption = nota
    ) +
    tema_incore() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

#' Cambio de cada región entre dos ediciones
#'
#' `general_cambio()` usa el puntaje general o el de un pilar, `indc_cambio()` el
#' puntaje de un indicador y `valor_cambio()` su valor en la unidad original. Las
#' regiones se ordenan de la mayor mejora al mayor retroceso. En
#' `valor_cambio()`, una reducción es una mejora si el indicador funciona así en
#' el índice, como en la anemia. "Sin cambio" reúne las diferencias que, con los
#' decimales del gráfico, se escriben como cero.
#'
#' @inheritParams parametros
#' @param desde,hasta Ediciones que se comparan. Si se omite `hasta`, se usa la
#'   más reciente.
#' @param pilar En `general_cambio()`, el pilar, por código o nombre. Con `NULL`
#'   se usa el índice general.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_cambio(2021, 2025)
#' general_cambio(2021, 2025, pilar = "SAL", regiones = "gr_sierra")
#' valor_cambio(2021, 2025, "INF7")
#' }
#' @name cambio
NULL

#' @rdname cambio
#' @export
general_cambio <- function(desde,
                           hasta = NULL,
                           pilar = NULL,
                           regiones = "ALL",
                           usar_codigos = TRUE,
                           incluir_peru = FALSE,
                           resaltar = NULL) {

  # ---- Validaciones ----
  ediciones <- .dos_ediciones(desde, hasta)
  pilar     <- .pilar_o_general(pilar, usar_codigos)

  # ---- Datos ----
  df <- .datos(
    tipo         = "puntaje",
    ediciones    = ediciones,
    pilar        = pilar,
    indicador    = "GEN",
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru
  )

  # ---- Gráfico ----
  .g_cambio(
    df,
    ediciones    = ediciones,
    titulo       = .nombre_pilar(pilar),
    subtitulo    = if (pilar == "GEN") "Puntaje general" else "Puntaje del pilar",
    nota         = .fuente_ipe(),
    eje          = .eje_puntaje,
    unidad       = .puntaje,
    limites      = c(0, 10),
    resaltar     = resaltar,
    usar_codigos = usar_codigos
  )
}

#' @rdname cambio
#' @export
indc_cambio <- function(desde,
                        hasta = NULL,
                        indicador = NULL,
                        regiones = "ALL",
                        usar_codigos = TRUE,
                        incluir_peru = FALSE,
                        resaltar = NULL) {

  # ---- Validaciones ----
  ediciones <- .dos_ediciones(desde, hasta)
  ind       <- .un_indicador(indicador, usar_codigos)

  # ---- Datos ----
  df <- .datos(
    tipo         = "puntaje",
    ediciones    = ediciones,
    pilar        = .pilares,
    indicador    = ind,
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru
  )

  # ---- Gráfico ----
  .g_cambio(
    df,
    ediciones    = ediciones,
    titulo       = .nombre_indicador(ind),
    subtitulo    = "Puntaje del indicador",
    nota         = .fuente_ipe(),
    eje          = .eje_puntaje,
    unidad       = .puntaje,
    limites      = c(0, 10),
    resaltar     = resaltar,
    usar_codigos = usar_codigos
  )
}

#' @rdname cambio
#' @export
valor_cambio <- function(desde,
                         hasta = NULL,
                         indicador = NULL,
                         regiones = "ALL",
                         usar_codigos = TRUE,
                         incluir_peru = FALSE,
                         resaltar = NULL) {

  # ---- Validaciones ----
  ediciones <- .dos_ediciones(desde, hasta)
  ind       <- .un_indicador(indicador, usar_codigos)

  # ---- Datos ----
  df <- .datos(
    tipo         = "valor",
    ediciones    = ediciones,
    pilar        = .pilares,
    indicador    = ind,
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru
  )
  unidad <- .unidad_de(df)

  # ---- Gráfico ----
  .g_cambio(
    df,
    ediciones    = ediciones,
    titulo       = .nombre_indicador(ind),
    subtitulo    = unidad,
    nota         = .nota_fuente(df),
    eje          = .cortar(.unidad_corta(unidad), 60),
    unidad       = unidad,
    sentido      = .sentido_indicador(ind, ediciones),
    resaltar     = resaltar,
    usar_codigos = usar_codigos
  )
}
