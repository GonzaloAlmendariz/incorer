# Familia general_: puntaje general del índice y de sus pilares ------------------

.pilares <- c("ECO", "LAB", "INF", "SAL", "EDU", "INS")

.elegir <- function(x, opciones) {
  if (length(x) > 1) x <- x[1]
  rlang::arg_match0(x, opciones, arg_nm = deparse(substitute(x)))
}

.una_edicion <- function(edicion) {
  # Sin indicarla, la más reciente de la base.
  if (missing(edicion) || is.null(edicion)) edicion <- max(.ediciones_base())
  .validar_ediciones(edicion, .ediciones_base(), "edicion", maximo = 1L)
}

.varias_ediciones <- function(ediciones, minimo = 1L) {
  # Sin indicarlas, todas las de la base.
  if (missing(ediciones) || is.null(ediciones)) ediciones <- .ediciones_base()
  .validar_ediciones(ediciones, .ediciones_base(), "ediciones", minimo)
}

# Título y subtítulo del puntaje general o de un pilar.
.titulo_general <- function(pilar, edicion) {
  if (is.null(pilar) || pilar == "GEN") {
    list(titulo = "Índice de Competitividad Regional",
         subtitulo = paste0("Puntaje general, INCORE ", edicion))
  } else {
    list(titulo = .nombre_pilar(pilar),
         subtitulo = paste0("Puntaje del pilar, INCORE ", edicion))
  }
}

#' Ranking de regiones por puntaje general
#'
#' Gráfico de barras con el puntaje general del índice o de un pilar.
#'
#' @inheritParams parametros
#' @param pilar Pilar, por código o nombre. Con `NULL` se usa el índice general.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_barras(2025)
#' general_barras(2025, pilar = "SAL", resaltar = "gr_selva")
#' }
#' @export
general_barras <- function(edicion = NULL,
                           pilar = NULL,
                           regiones = "ALL",
                           usar_codigos = TRUE,
                           incluir_peru = FALSE,
                           paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                           mostrar_leyenda = FALSE,
                           resaltar = NULL) {
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  pilar <- if (is.null(pilar)) "GEN" else .un_pilar(pilar, usar_codigos)
  df <- .datos("puntaje", edicion, pilar, "GEN", regiones, usar_codigos,
               incluir_peru)
  df$texto <- .formato_valor(df$valor, .puntaje)
  txt <- .titulo_general(pilar, edicion)
  .g_barras(df, txt$titulo, txt$subtitulo, .fuente_ipe(), paleta,
            mostrar_leyenda, resaltar, usar_codigos, limites = c(0, 10),
            eje = "Puntaje (0 a 10)")
}

#' Distancia de cada región al promedio
#'
#' Muestra el puntaje general, o el de un pilar, y su distancia al promedio.
#'
#' @inheritParams general_barras
#' @param promedio_nacional Si es `TRUE`, el promedio se calcula con las 25
#'   regiones. Si es `FALSE`, con las regiones seleccionadas.
#' @param esquema Criterio de color: `"binario"` separa por encima y por debajo
#'   del promedio, `"divergente"` usa una escala continua, `"semaforo"` forma
#'   tres grupos con un margen de 0.25 puntos, `"region"` usa un color por
#'   región y `"monocromo"`, uno solo.
#' @param color_arriba,color_abajo Colores para los puntajes por encima y por
#'   debajo del promedio.
#' @param paleta_region Paleta del esquema `"region"`.
#' @param color_mono Color del esquema `"monocromo"`.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_media(2025)
#' general_media(2025, pilar = "SAL", regiones = "gr_sur",
#'               promedio_nacional = TRUE)
#' }
#' @export
general_media <- function(edicion = NULL,
                          pilar = NULL,
                          regiones = "ALL",
                          usar_codigos = TRUE,
                          promedio_nacional = FALSE,
                          esquema = c("binario", "divergente", "semaforo",
                                      "region", "monocromo"),
                          color_arriba = "#0B5E90",
                          color_abajo = "#A0134F",
                          paleta_region = c("incorer", "ipe", "okabe_ito",
                                            "viridis"),
                          color_mono = "#7486EE",
                          mostrar_leyenda = FALSE) {
  edicion <- .una_edicion(edicion)
  esquema <- .elegir(esquema, .esquemas)
  paleta_region <- .elegir(paleta_region, .paletas_discretas)
  pilar <- if (is.null(pilar)) "GEN" else .un_pilar(pilar, usar_codigos)
  df <- .datos("puntaje", edicion, pilar, "GEN", regiones, usar_codigos)
  df$texto <- .formato_valor(df$valor, .puntaje)
  prom <- .promedio(df, promedio_nacional, edicion, pilar, "GEN")
  txt <- .titulo_general(pilar, edicion)
  .g_media(df, prom$valor, prom$texto, txt$titulo, txt$subtitulo, esquema,
           color_arriba, color_abajo, paleta_region, color_mono,
           mostrar_leyenda)
}

# Promedio simple de las regiones, con el nombre de lo que promedia.
.promedio <- function(df, nacional, edicion, pilar, indicador) {
  todas <- .datos("puntaje", edicion, pilar, indicador)
  completo <- setequal(todas$region, df$region)
  if (isTRUE(nacional) || completo) {
    list(valor = mean(todas$valor, na.rm = TRUE),
         texto = paste("Promedio de las", sum(!is.na(todas$valor)), "regiones"))
  } else {
    list(valor = mean(df$valor, na.rm = TRUE),
         texto = paste("Promedio de las", sum(!is.na(df$valor)),
                       "regiones seleccionadas"))
  }
}

#' Mapa del puntaje general
#'
#' @inheritParams parametros
#' @param pilar Pilar, por código o nombre. Con `NULL` se usa el índice general.
#' @param mapa_sf Mapa propio, en formato `sf` y con la columna `region`. Por
#'   defecto se usa [peru_mapa].
#' @param paleta Paleta de colores continua.
#' @param simplificar Tolerancia para simplificar los límites, en grados. Con 0
#'   no se simplifican.
#' @param zoom Si es `TRUE`, acerca el mapa a las regiones seleccionadas.
#' @param expand_zoom Margen alrededor de las regiones, como proporción.
#' @param etiquetas Rótulos: `"region"` muestra el nombre y el dato, `"repel"`
#'   solo el dato sin superposiciones, `"texto"` el dato dentro de cada región y
#'   `"ninguna"` los omite.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_mapa(2025)
#' general_mapa(2025, regiones = "gr_sur", zoom = TRUE, etiquetas = "region")
#' }
#' @export
general_mapa <- function(edicion = NULL,
                         regiones = "ALL",
                         usar_codigos = TRUE,
                         mapa_sf = NULL,
                         paleta = c("incorer", "blues", "greens", "viridis",
                                    "cividis", "magma", "divergente"),
                         simplificar = 0,
                         zoom = FALSE,
                         expand_zoom = 0.04,
                         etiquetas = c("region", "repel", "texto", "ninguna"),
                         pilar = NULL) {
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_continuas)
  etiquetas <- .elegir(etiquetas, .etiquetas_mapa)
  pilar <- if (is.null(pilar)) "GEN" else .un_pilar(pilar, usar_codigos)
  df <- .datos("puntaje", edicion, pilar, "GEN", regiones, usar_codigos)
  txt <- .titulo_general(pilar, edicion)
  .g_mapa(df, txt$titulo, txt$subtitulo, .fuente_ipe(), paleta, c(0, 10),
          "Puntaje (0 a 10)", .puntaje, mapa_sf, simplificar, zoom,
          expand_zoom, etiquetas)
}

#' Radar de los seis pilares
#'
#' Compara el perfil de varias regiones en los seis pilares del índice.
#'
#' @inheritParams parametros
#' @param regiones Vector de códigos, nombres o grupos. Con `"AUTO3"` se eligen
#'   la región de mayor promedio, la central y la de menor promedio.
#' @param max_regiones Número de regiones a partir del cual se advierte que las
#'   líneas se superponen.
#' @param alpha Opacidad del relleno, de 0 a 1.
#' @param etiquetas_pilares Con `"corto"`, el nombre de cada pilar se divide en
#'   varias líneas. Con `"largo"` va en una sola.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_radar(2025, regiones = c("AQP", "CUS", "LAL"))
#' }
#' @export
general_radar <- function(edicion = NULL,
                          regiones = "AUTO3",
                          usar_codigos = TRUE,
                          max_regiones = 6,
                          alpha = 0.12,
                          paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                          mostrar_puntos = TRUE,
                          etiquetas_pilares = c("corto", "largo")) {
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  etiquetas_pilares <- .elegir(etiquetas_pilares, c("corto", "largo"))
  auto <- is.null(regiones) || identical(regiones, "AUTO3")
  df <- .datos("puntaje", edicion, .pilares, "GEN",
               if (auto) "ALL" else regiones, usar_codigos)
  df$eje <- df$pilar_cod
  if (auto) {
    elegidas <- .auto3(df)
    df <- df[df$region %in% elegidas, ]
    df <- df[order(match(df$region, elegidas)), ]
  }
  nombres <- .nombre_pilar(.pilares)
  if (etiquetas_pilares == "corto") nombres <- .cortar(nombres, 10)
  .g_radar(df, stats::setNames(nombres, .pilares),
           "Índice de Competitividad Regional",
           paste0("Puntaje por pilar (0 a 10), INCORE ", edicion),
           paleta, alpha, mostrar_puntos, max_regiones)
}

#' Evolución del puntaje general o de los pilares
#'
#' Con la paleta `"incorer"` y más de siete regiones, el gráfico deja las líneas
#' en gris y destaca la primera y la última. El argumento `resaltar` permite
#' elegir otras.
#'
#' @inheritParams parametros
#' @param modo `"general"` muestra el índice y `"pilares"`, un panel por pilar.
#' @param pilares Pilares que se incluyen con `modo = "pilares"`. Con `NULL` se
#'   incluyen los seis.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_largo(2016:2025, resaltar = c("Moquegua", "Cusco"))
#' general_largo(2020:2025, regiones = c("AQP", "CUS"), modo = "pilares")
#' }
#' @export
general_largo <- function(ediciones = NULL,
                          regiones = "ALL",
                          usar_codigos = TRUE,
                          modo = c("general", "pilares"),
                          pilares = NULL,
                          paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                          mostrar_puntos = TRUE,
                          resaltar = NULL) {
  ediciones <- .varias_ediciones(ediciones, 2L)
  modo <- .elegir(modo, c("general", "pilares"))
  paleta <- .elegir(paleta, .paletas_discretas)
  if (modo == "general") {
    df <- .datos("puntaje", ediciones, "GEN", "GEN", regiones, usar_codigos)
    que <- "Puntaje general"
  } else {
    pilares <- .elegir_pilares(pilares, usar_codigos)
    df <- .datos("puntaje", ediciones, pilares, "GEN", regiones, usar_codigos)
    df$panel <- factor(.nombre_pilar(df$pilar_cod), .nombre_pilar(pilares))
    que <- "Puntaje por pilar"
  }
  .g_largo(df, ediciones, "Índice de Competitividad Regional",
           paste0(que, ", ", .con_edicion(ediciones)), .fuente_ipe(), paleta,
           mostrar_puntos, resaltar, usar_codigos, eje = "Puntaje (0 a 10)")
}

.elegir_pilares <- function(pilares, usar_codigos) {
  if (is.null(pilares) || identical(pilares, "ALL")) return(.pilares)
  elegidos <- intersect(.pilares, .codigo_pilar(pilares, usar_codigos))
  if (!length(elegidos)) {
    stop("`pilares` debe incluir al menos uno de los seis pilares.",
         call. = FALSE)
  }
  elegidos
}

#' Mapa de calor del puntaje general por edición
#'
#' @inheritParams parametros
#' @param ordenar Orden de las regiones: `"por_ultimo"` usa la última edición,
#'   `"por_promedio"`, el promedio del periodo, y `"ninguno"` es alfabético.
#' @param paleta Paleta de colores continua.
#' @param anotar Si es `TRUE`, escribe el puntaje en cada celda.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_heatmap(2016:2025, anotar = TRUE)
#' }
#' @export
general_heatmap <- function(ediciones = NULL,
                            regiones = "ALL",
                            usar_codigos = TRUE,
                            ordenar = c("por_ultimo", "por_promedio",
                                        "ninguno"),
                            paleta = c("incorer", "blues", "greens", "viridis",
                                       "cividis", "magma", "divergente"),
                            anotar = FALSE,
                            mostrar_leyenda = TRUE) {
  ediciones <- .varias_ediciones(ediciones, 2L)
  ordenar <- .elegir(ordenar, c("por_ultimo", "por_promedio", "ninguno"))
  paleta <- .elegir(paleta, .paletas_continuas)
  df <- .datos("puntaje", ediciones, "GEN", "GEN", regiones, usar_codigos)
  df$columna <- factor(df$edicion, levels = ediciones)
  .g_calor(df, "Índice de Competitividad Regional",
           paste0("Puntaje general, ", .con_edicion(ediciones)), paleta,
           ordenar, anotar, mostrar_leyenda)
}

#' Puntaje de cada región en los pilares
#'
#' Cada punto es una región y cada fila, un pilar.
#'
#' @inheritParams parametros
#' @param pilares `"ALL"` para los seis pilares, o un vector de códigos o
#'   nombres.
#' @param mostrar_promedio Si es `TRUE`, marca el promedio de las regiones.
#' @param promedio_shape,promedio_size,promedio_color,promedio_fill Forma,
#'   tamaño, borde y relleno de la marca del promedio.
#' @param jitter_width Separación de los puntos dentro de la fila.
#' @param jitter_height Desplazamiento sobre el eje del puntaje. Con 0, cada
#'   punto queda en su puntaje exacto.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_dispersion_pilares(2025, resaltar = c("Loreto", "Moquegua"))
#' }
#' @export
general_dispersion_pilares <- function(edicion = NULL,
                                       regiones = "ALL",
                                       pilares = "ALL",
                                       usar_codigos = TRUE,
                                       paleta = c("incorer", "ipe",
                                                  "okabe_ito", "viridis"),
                                       mostrar_promedio = TRUE,
                                       promedio_shape = 23,
                                       promedio_size = 3.5,
                                       promedio_color = "#331723",
                                       promedio_fill = "white",
                                       jitter_width = 0.08,
                                       jitter_height = 0,
                                       resaltar = NULL) {
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  pilares <- .elegir_pilares(pilares, usar_codigos)
  df <- .datos("puntaje", edicion, pilares, "GEN", regiones, usar_codigos)
  df$categoria <- factor(.nombre_pilar(df$pilar_cod),
                         rev(.nombre_pilar(pilares)))
  subtitulo <- paste0("Puntaje por pilar, INCORE ", edicion)
  if (isTRUE(mostrar_promedio)) {
    subtitulo <- paste0(subtitulo, ". Rombo: promedio de las regiones")
  }
  .g_puntos(df, "Índice de Competitividad Regional", subtitulo, .fuente_ipe(),
            paleta, resaltar, usar_codigos,
            if (isTRUE(mostrar_promedio)) {
              list(shape = promedio_shape, size = promedio_size,
                   color = promedio_color, fill = promedio_fill)
            },
            jitter_width, jitter_height)
}

#' Distribución de los puntajes por pilar
#'
#' @inheritParams parametros
#' @param modo `"pilares"` muestra un diagrama por pilar y `"general"`, el del
#'   índice.
#' @param tipo `"boxplot"` (diagrama de caja) o `"violin"`.
#' @param jitter Si es `TRUE`, agrega un punto por región.
#' @param paleta Paleta de colores. Con `"incorer"` se usa un solo color.
#' @param linea_promedio Si es `TRUE`, marca el promedio de las regiones.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' general_distribucion(2025, jitter = TRUE)
#' }
#' @export
general_distribucion <- function(edicion = NULL,
                                 modo = c("pilares", "general"),
                                 regiones = "ALL",
                                 usar_codigos = TRUE,
                                 tipo = c("boxplot", "violin"),
                                 jitter = FALSE,
                                 paleta = c("incorer", "blues", "viridis",
                                            "cividis"),
                                 linea_promedio = TRUE,
                                 mostrar_leyenda = FALSE) {
  edicion <- .una_edicion(edicion)
  modo <- .elegir(modo, c("pilares", "general"))
  tipo <- .elegir(tipo, c("boxplot", "violin"))
  paleta <- .elegir(paleta, .paletas_continuas)
  general <- modo == "general"
  df <- .datos("puntaje", edicion, if (general) "GEN" else .pilares, "GEN",
               regiones, usar_codigos)
  df$categoria <- if (general) "Índice general" else .nombre_pilar(df$pilar_cod)
  .g_distribucion(
    df, "Índice de Competitividad Regional",
    paste0(if (general) "Puntaje general" else "Puntaje por pilar",
           ", INCORE ", edicion),
    .fuente_ipe(), tipo, jitter, paleta, linea_promedio, mostrar_leyenda
  )
}
