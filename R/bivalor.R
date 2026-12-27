# Familia bivalor_: relación entre indicadores, en su unidad original ---------------

.par_indicadores <- function(edicion, ind_x, ind_y, regiones, usar_codigos,
                             incluir_peru) {
  x <- .un_indicador(ind_x, usar_codigos, nombre = "ind_x")
  y <- .un_indicador(ind_y, usar_codigos, nombre = "ind_y")
  if (x == y) {
    stop("`ind_x` e `ind_y` son el mismo indicador.", call. = FALSE)
  }
  df <- .datos("valor", edicion, NULL, c(x, y), regiones, usar_codigos,
               incluir_peru)
  list(x = x, y = y, datos = df)
}

#' Relación entre dos indicadores
#'
#' Diagrama de dispersión con una región por punto, en la unidad original de
#' cada indicador.
#'
#' @inheritParams parametros
#' @param ind_x,ind_y Indicadores de los ejes, por código, número o nombre.
#' @param paleta Con `"incorer"` y `"mono"` se usa un solo color y cada punto
#'   lleva el nombre de la región. Las demás asignan un color a cada una.
#' @param color_mono Color de la paleta `"mono"`.
#' @param modo `"resaltar"` destaca las regiones de `highlight_regiones` y deja
#'   las demás en gris.
#' @param highlight_regiones Regiones que se destacan, por código, nombre o
#'   grupo. Si se indican, no hace falta cambiar `modo`.
#' @param highlight_color Color de las regiones destacadas.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' bivalor_dispersion(2025, "INF1", "SAL1")
#' bivalor_dispersion(2025, "INF1", "SAL1",
#'                    highlight_regiones = c("Loreto", "Puno"))
#' }
#' @export
bivalor_dispersion <- function(edicion = NULL,
                               ind_x,
                               ind_y,
                               regiones = "ALL",
                               usar_codigos = TRUE,
                               incluir_peru = FALSE,
                               paleta = c("incorer", "ipe", "okabe_ito",
                                          "viridis", "mono"),
                               color_mono = "#7486EE",
                               modo = c("normal", "resaltar"),
                               highlight_regiones = character(0),
                               highlight_color = "#A0134F",
                               mostrar_leyenda = TRUE) {
  if (missing(ind_x)) ind_x <- NULL
  if (missing(ind_y)) ind_y <- NULL
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, c(.paletas_discretas, "mono"))
  modo <- .elegir(modo, c("normal", "resaltar"))
  par <- .par_indicadores(edicion, ind_x, ind_y, regiones, usar_codigos,
                          incluir_peru)
  en_x <- par$datos[par$datos$ind_cod == par$x, ]
  en_y <- par$datos[par$datos$ind_cod == par$y, ]
  df <- tibble::tibble(region = en_x$region, x = en_x$valor,
                       y = en_y$valor[match(en_x$region, en_y$region)])
  df <- df[stats::complete.cases(df), ]
  if (!nrow(df)) {
    stop("Ninguna región tiene datos en los dos indicadores.", call. = FALSE)
  }

  resaltadas <- .resaltadas(highlight_regiones, df$region, usar_codigos)
  if (modo == "resaltar" && !length(resaltadas)) {
    stop("Indica en `highlight_regiones` qué regiones se destacan.",
         call. = FALSE)
  }
  un_color <- length(resaltadas) || paleta %in% c("incorer", "mono")
  df$frente <- if (length(resaltadas)) df$region %in% resaltadas else TRUE

  p <- ggplot2::ggplot(df, ggplot2::aes(.data$x, .data$y))
  if (un_color) {
    color <- if (length(resaltadas)) {
      highlight_color
    } else if (paleta == "mono") {
      color_mono
    } else {
      .color[["azul"]]
    }
    p <- p +
      ggplot2::geom_point(data = df[!df$frente, ], size = 3,
                          colour = .color[["tenue"]]) +
      ggplot2::geom_point(data = df[df$frente, ], size = 3.8, shape = 21,
                          fill = color, colour = "white", stroke = 0.8) +
      .g_repel(
        data = df[df$frente, ], ggplot2::aes(label = .data$region),
        size = 3.2, seed = 4, colour = .color[["tinta"]], bg.colour = "white",
        bg.r = 0.12, box.padding = 0.35, point.padding = 0.15,
        min.segment.length = 0.3, segment.size = 0.3,
        segment.colour = .color[["gris"]], max.overlaps = Inf,
        max.time = 2, max.iter = 20000
      )
  } else {
    niveles <- sort(unique(df$region))
    p <- p +
      ggplot2::geom_point(ggplot2::aes(colour = .data$region), size = 3) +
      ggplot2::scale_colour_manual(
        values = stats::setNames(.colores_discretos(length(niveles), paleta),
                                 niveles),
        name = NULL, guide = if (isTRUE(mostrar_leyenda)) "legend" else "none"
      )
  }
  nombres <- .nombre_indicador(c(par$x, par$y))
  eje <- function(i, d) {
    .cortar(paste0(nombres[i], " (", .minuscula(.unidad_corta(.unidad_de(d))),
                   ")"), 70)
  }
  p +
    ggplot2::scale_x_continuous(labels = .marca_eje) +
    ggplot2::scale_y_continuous(labels = .marca_eje) +
    ggplot2::labs(
      title = .cortar(paste(nombres[1], "y", .minuscula(nombres[2])), 60),
      subtitle = paste0("Un punto por región, INCORE ", edicion),
      x = eje(1, en_x), y = eje(2, en_y), caption = .nota_fuente(par$datos)
    ) +
    tema_incore()
}

# 1 si el dato está por encima de sus vecinos en la serie y -1 si está por debajo.
.lado_rotulo <- function(x) {
  n <- length(x)
  if (n < 2) return(rep(1, n))
  vecinos <- rowMeans(cbind(c(NA, x[-n]), c(x[-1], NA)), na.rm = TRUE)
  ifelse(x >= vecinos, 1, -1)
}

# Minúscula inicial, salvo en siglas como "PBI".
.minuscula <- function(x) {
  sigla <- grepl("^[A-ZÁÉÍÓÚÑ]{2,}", x)
  ifelse(sigla, x, paste0(tolower(substr(x, 1, 1)), substring(x, 2)))
}

#' Evolución de dos indicadores
#'
#' Promedio simple de las regiones seleccionadas en cada edición. Cada indicador
#' ocupa un panel con su propia escala, para no sugerir una relación que dependa
#' de cómo se ajusten dos ejes.
#'
#' @inheritParams bivalor_dispersion
#' @param ediciones Ediciones del INCORE, por ejemplo `2016:2025`. Si se omiten,
#'   se usan todas las de la base.
#' @param col_x,col_y Colores de cada indicador.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' bivalor_largo(2016:2025, "EDU2", "EDU3", regiones = "gr_sur")
#' }
#' @export
bivalor_largo <- function(ediciones = NULL,
                          ind_x,
                          ind_y,
                          regiones = "ALL",
                          usar_codigos = TRUE,
                          incluir_peru = FALSE,
                          col_x = "#7486EE",
                          col_y = "#A0134F") {
  if (missing(ind_x)) ind_x <- NULL
  if (missing(ind_y)) ind_y <- NULL
  ediciones <- .varias_ediciones(ediciones, 2L)
  par <- .par_indicadores(ediciones, ind_x, ind_y, regiones, usar_codigos,
                          incluir_peru)
  df <- .un_valor(par$datos)
  region <- unique(df$region)
  medias <- dplyr::summarise(df, valor = mean(.data$valor),
                             .by = c("ind_cod", "edicion"))
  codigos <- c(par$x, par$y)
  unidades <- df$unidad[match(codigos, df$ind_cod)]
  rotulos <- .cortar(paste0(.nombre_indicador(codigos), " (",
                            .minuscula(.unidad_corta(unidades)), ")"), 80)
  medias$panel <- factor(rotulos[match(medias$ind_cod, codigos)], rotulos)
  medias$texto <- .formato_valor(medias$valor,
                                 unidades[match(medias$ind_cod, codigos)])
  # El dato va encima de la línea en los máximos y debajo en los mínimos.
  medias <- medias[order(medias$panel, medias$edicion), ]
  medias <- dplyr::mutate(medias, lado = .lado_rotulo(.data$valor),
                          .by = "panel")

  ggplot2::ggplot(medias, ggplot2::aes(.data$edicion, .data$valor,
                                       colour = .data$panel)) +
    ggplot2::geom_line(linewidth = 1.1) +
    ggplot2::geom_point(size = 2.6) +
    .g_texto(
      ggplot2::aes(label = .data$texto,
                   vjust = ifelse(.data$lado > 0, -0.9, 1.9)),
      size = 3.1, colour = .color[["tinta"]]
    ) +
    ggplot2::facet_wrap(~panel, ncol = 1, scales = "free_y") +
    ggplot2::scale_colour_manual(
      values = stats::setNames(c(col_x, col_y), rotulos), guide = "none"
    ) +
    ggplot2::scale_x_continuous(breaks = ediciones) +
    ggplot2::scale_y_continuous(
      labels = .marca_eje,
      expand = ggplot2::expansion(mult = c(0.2, 0.2))
    ) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = .cortar(paste(.nombre_indicador(par$x), "y",
                            .minuscula(.nombre_indicador(par$y))), 60),
      subtitle = paste0(
        if (length(region) == 1) region
        else paste("Promedio simple de", length(region), "regiones"),
        ", ", .con_edicion(sort(unique(medias$edicion)))
      ),
      x = NULL, y = NULL, caption = .nota_fuente(df)
    ) +
    tema_incore()
}

#' Correlaciones entre indicadores
#'
#' Matriz con la dispersión, la distribución y el coeficiente de correlación de
#' cada par de indicadores, en su unidad original.
#'
#' El signo depende del sentido del indicador. En anemia infantil, por ejemplo,
#' un valor mayor es un peor resultado, por lo que una correlación negativa con
#' el logro educativo indica que ambos resultados mejoran juntos.
#'
#' @inheritParams parametros
#' @param indicadores Vector con al menos dos indicadores, por código, número o
#'   nombre.
#' @param metodo `"spearman"` (por rangos) o `"pearson"` (lineal).
#' @param paleta_cor Colores del coeficiente: `"rb"` usa dos tonos según el
#'   signo y `"viridis"`, una escala continua.
#' @param alpha_puntos Opacidad de los puntos, de 0 a 1.
#' @return Una matriz de gráficos de GGally.
#' @examples
#' \dontrun{
#' bivalor_correlaciones(2025, c("INF1", "SAL2", "EDU2"))
#' }
#' @export
bivalor_correlaciones <- function(edicion = NULL,
                                  indicadores,
                                  regiones = "ALL",
                                  usar_codigos = TRUE,
                                  incluir_peru = FALSE,
                                  metodo = c("spearman", "pearson"),
                                  paleta_cor = c("rb", "viridis"),
                                  alpha_puntos = 0.8) {
  .requiere("GGally", "dibujar la matriz de correlaciones")
  edicion <- .una_edicion(edicion)
  metodo <- .elegir(metodo, c("spearman", "pearson"))
  paleta_cor <- .elegir(paleta_cor, c("rb", "viridis"))
  codigos <- if (missing(indicadores)) character(0) else
    .codigo_indicador(indicadores, usar_codigos)
  if (length(codigos) < 2) {
    stop("`indicadores` necesita al menos dos indicadores distintos.",
         call. = FALSE)
  }
  df <- .datos("valor", edicion, NULL, codigos, regiones, usar_codigos,
               incluir_peru)
  ancha <- tidyr::pivot_wider(df[c("region", "ind_cod", "valor")],
                              names_from = "ind_cod", values_from = "valor")
  datos <- as.data.frame(ancha[intersect(codigos, names(ancha))])
  casos <- colSums(!is.na(datos))
  if (any(casos < 3)) {
    warning("Sin datos suficientes: ",
            paste(names(casos)[casos < 3], collapse = ", "), ".", call. = FALSE)
    datos <- datos[casos >= 3]
  }
  if (ncol(datos) < 2) {
    stop("Quedan menos de dos indicadores con datos suficientes.",
         call. = FALSE)
  }

  colores <- if (paleta_cor == "rb") {
    .colores_continuos("divergente")
  } else {
    .colores_continuos("viridis")
  }
  coeficiente <- function(data, mapping, ...) {
    x <- rlang::eval_tidy(mapping$x, data)
    y <- rlang::eval_tidy(mapping$y, data)
    r <- suppressWarnings(stats::cor(x, y, use = "complete.obs",
                                     method = metodo))
    fondo <- if (is.na(r)) "#FFFFFF" else
      scales::gradient_n_pal(colores)((r + 1) / 2)
    ggplot2::ggplot() +
      ggplot2::annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1,
                        fill = fondo) +
      ggplot2::annotate(
        "text", x = 0.5, y = 0.5, size = 5, fontface = "bold",
        family = .letra(),
        label = if (is.na(r)) "s. d." else sprintf("%.2f", r),
        colour = .tinta_sobre(fondo)
      ) +
      ggplot2::theme_void()
  }
  metodo_txt <- c(spearman = "Spearman", pearson = "Pearson")[[metodo]]

  GGally::ggpairs(
    datos,
    upper = list(continuous = GGally::wrap(
      "points", alpha = alpha_puntos, size = 1.6, colour = .color[["azul"]]
    )),
    lower = list(continuous = coeficiente),
    diag = list(continuous = GGally::wrap(
      "densityDiag", fill = "#DDE2FC", colour = .color[["oscuro"]]
    )),
    columnLabels = .cortar(.nombre_indicador(names(datos)), 17)
  ) +
    ggplot2::labs(
      title = "Correlación entre indicadores",
      subtitle = paste0("Coeficiente de ", metodo_txt, " con los datos de ",
                        length(unique(df$region)), " regiones, INCORE ",
                        edicion),
      caption = .nota_fuente(df)
    ) +
    tema_incore(base_size = 11) +
    ggplot2::theme(
      strip.text = ggplot2::element_text(hjust = 0.5, size = 8.5),
      axis.text = ggplot2::element_blank()
    )
}
