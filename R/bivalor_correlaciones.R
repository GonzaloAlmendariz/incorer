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
#' @family bivalor
#' @examples
#' \dontrun{
#' bivalor_correlaciones(2025, c("INF1", "SAL2", "EDU2"))
#' }
#' @export
bivalor_correlaciones <- function(edicion = NULL,
                                  indicadores = NULL,
                                  regiones = "ALL",
                                  usar_codigos = TRUE,
                                  incluir_peru = FALSE,
                                  metodo = c("spearman", "pearson"),
                                  paleta_cor = c("rb", "viridis"),
                                  alpha_puntos = 0.8) {

  # ---- Validaciones ----
  .requiere("GGally", "dibujar la matriz de correlaciones")
  edicion    <- .una_edicion(edicion)
  metodo     <- .elegir(metodo, c("spearman", "pearson"))
  paleta_cor <- .elegir(paleta_cor, c("rb", "viridis"))
  codigos    <- if (!is.null(indicadores)) .codigo_indicador(indicadores, usar_codigos)
  if (length(codigos) < 2) {
    stop("`indicadores` necesita al menos dos indicadores distintos.",
         call. = FALSE)
  }

  # ---- Datos: una fila por región y una columna por indicador ----
  df <- .datos(
    tipo         = "valor",
    ediciones    = edicion,
    indicador    = codigos,
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru
  )
  datos <- df |>
    dplyr::select("region", "ind_cod", "valor") |>
    tidyr::pivot_wider(names_from = "ind_cod", values_from = "valor") |>
    dplyr::select(dplyr::any_of(codigos)) |>
    as.data.frame()

  # ---- Indicadores con datos suficientes ----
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

  # ---- Celda con el coeficiente ----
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
  # ---- Gráfico ----
  metodo_txt <- c(spearman = "Spearman", pearson = "Pearson")[[metodo]]

  GGally::ggpairs(
    datos,
    upper = list(continuous = GGally::wrap(
      "points", alpha = alpha_puntos, size = 1.6, colour = .color[["dato"]]
    )),
    lower = list(continuous = coeficiente),
    diag = list(continuous = GGally::wrap(
      "densityDiag", fill = .color[["dato_fondo"]], colour = .color[["dato_fuerte"]]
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
