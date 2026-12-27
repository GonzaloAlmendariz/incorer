# Familias indc_ (puntaje de 0 a 10) y valor_ (unidad original) -------------------

# Indicador único, validado contra el pilar si se indicó.
.resolver_indicador <- function(indicador, pilar, usar_codigos) {
  # `pilar` es el segundo argumento de algunas funciones. Si se escribe ahí un
  # indicador, como en indc_barras(2025, "SAL2"), se usa como tal.
  if (is.null(indicador) && length(pilar) == 1L && !.es_pilar(pilar, usar_codigos)) {
    indicador <- pilar
    pilar <- NULL
  }
  if (!is.null(pilar)) pilar <- .un_pilar(pilar, usar_codigos)
  .un_indicador(indicador, usar_codigos, pilar)
}

.unidad_de <- function(df) df$unidad[!is.na(df$unidad)][1]

.subtitulo_valor <- function(df, edicion) {
  paste0(.unidad_de(df), ", INCORE ", edicion)
}

#' Ranking de regiones por indicador
#'
#' `indc_barras()` usa el puntaje de 0 a 10 y `valor_barras()`, el valor en su
#' unidad original.
#'
#' En el puntaje, un número mayor siempre es un mejor resultado. En el valor
#' original depende del indicador: en anemia infantil, por ejemplo, un
#' porcentaje mayor es un peor resultado.
#'
#' @inheritParams parametros
#' @param pilar Opcional. Si se indica, se comprueba que el indicador pertenece
#'   a ese pilar. También admite el indicador, si `indicador` se omite.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_barras(2025, indicador = "EDU2", resaltar = "Cusco")
#' valor_barras(2025, "EDU2", incluir_peru = TRUE)
#' }
#' @export
indc_barras <- function(edicion = NULL,
                        pilar = NULL,
                        indicador = NULL,
                        regiones = "ALL",
                        usar_codigos = TRUE,
                        incluir_peru = FALSE,
                        paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                        mostrar_leyenda = FALSE,
                        resaltar = NULL) {
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  ind <- .resolver_indicador(indicador, pilar, usar_codigos)
  df <- .datos("puntaje", edicion, NULL, ind, regiones, usar_codigos,
               incluir_peru)
  df$texto <- .formato_valor(df$valor, .puntaje)
  .g_barras(df, .nombre_indicador(ind),
            paste0("Puntaje del indicador, INCORE ", edicion), .fuente_ipe(),
            paleta, mostrar_leyenda, resaltar, usar_codigos,
            limites = c(0, 10), eje = "Puntaje (0 a 10)")
}

#' @rdname indc_barras
#' @param label_indicador `"nombre"` o `"cod"`. Determina si el título usa el
#'   nombre o el código del indicador.
#' @export
valor_barras <- function(edicion = NULL,
                         pilar = NULL,
                         indicador = NULL,
                         regiones = "ALL",
                         usar_codigos = TRUE,
                         incluir_peru = FALSE,
                         paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                         mostrar_leyenda = FALSE,
                         label_indicador = c("nombre", "cod"),
                         resaltar = NULL) {
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  label_indicador <- .elegir(label_indicador, c("nombre", "cod"))
  ind <- .resolver_indicador(indicador, pilar, usar_codigos)
  df <- .datos("valor", edicion, NULL, ind, regiones, usar_codigos,
               incluir_peru)
  df$texto <- .formato_valor(df$valor, .unidad_de(df))
  .g_barras(df, if (label_indicador == "cod") ind else .nombre_indicador(ind),
            .subtitulo_valor(df, edicion), .nota_fuente(df), paleta,
            mostrar_leyenda, resaltar, usar_codigos)
}

#' Mapa de un indicador
#'
#' `indc_mapa()` usa el puntaje de 0 a 10 y `valor_mapa()`, el valor en su unidad
#' original.
#'
#' @inheritParams general_mapa
#' @param indicador Indicador, por código, número o nombre.
#' @param pilar Opcional. Si se indica, se comprueba que el indicador pertenece
#'   a ese pilar.
#' @param subtitulo_nombre Si es `FALSE`, el título usa el código del indicador.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_mapa(2025, "SAL2")
#' valor_mapa(2025, "SAL2", regiones = "gr_sur", zoom = TRUE)
#' }
#' @export
indc_mapa <- function(edicion = NULL,
                      indicador,
                      pilar = NULL,
                      regiones = "ALL",
                      usar_codigos = TRUE,
                      mapa_sf = NULL,
                      paleta = c("incorer", "blues", "greens", "viridis",
                                 "cividis", "magma", "divergente"),
                      simplificar = 0,
                      zoom = FALSE,
                      expand_zoom = 0.04,
                      etiquetas = c("region", "repel", "texto", "ninguna"),
                      subtitulo_nombre = TRUE) {
  if (missing(indicador)) indicador <- NULL
  .mapa_indicador("puntaje", .una_edicion(edicion), indicador, pilar, regiones,
                  usar_codigos, mapa_sf, paleta, simplificar, zoom, expand_zoom,
                  etiquetas, subtitulo_nombre)
}

#' @rdname indc_mapa
#' @export
valor_mapa <- function(edicion = NULL,
                       indicador,
                       pilar = NULL,
                       regiones = "ALL",
                       usar_codigos = TRUE,
                       mapa_sf = NULL,
                       paleta = c("incorer", "blues", "greens", "viridis",
                                  "cividis", "magma", "divergente"),
                       simplificar = 0,
                       zoom = FALSE,
                       expand_zoom = 0.04,
                       etiquetas = c("region", "repel", "texto", "ninguna"),
                       subtitulo_nombre = TRUE) {
  if (missing(indicador)) indicador <- NULL
  .mapa_indicador("valor", .una_edicion(edicion), indicador, pilar, regiones,
                  usar_codigos, mapa_sf, paleta, simplificar, zoom, expand_zoom,
                  etiquetas, subtitulo_nombre)
}

.mapa_indicador <- function(tipo, edicion, indicador, pilar, regiones,
                            usar_codigos, mapa_sf, paleta, simplificar, zoom,
                            expand_zoom, etiquetas, con_nombre) {
  paleta <- .elegir(paleta, .paletas_continuas)
  etiquetas <- .elegir(etiquetas, .etiquetas_mapa)
  ind <- .resolver_indicador(indicador, pilar, usar_codigos)
  df <- .datos(tipo, edicion, NULL, ind, regiones, usar_codigos)
  unidad <- .unidad_de(df)
  puntaje <- tipo == "puntaje"
  .g_mapa(
    df, if (isTRUE(con_nombre)) .nombre_indicador(ind) else ind,
    if (puntaje) paste0("Puntaje del indicador, INCORE ", edicion)
    else .subtitulo_valor(df, edicion),
    .nota_fuente(df, tipo), paleta,
    if (puntaje) c(0, 10) else .limites_valor(df$valor),
    # Una unidad sin nombre corto ya está completa en el subtítulo.
    if (puntaje) "Puntaje (0 a 10)"
    else if (.unidad_corta(unidad) != unidad) .unidad_corta(unidad),
    unidad, mapa_sf, simplificar, zoom, expand_zoom, etiquetas
  )
}

#' Distancia de cada región al promedio en un indicador
#'
#' El promedio se calcula con las regiones seleccionadas, salvo que se pida
#' `promedio_nacional = TRUE`. El subtítulo indica cuántas regiones promedia.
#'
#' @inheritParams general_media
#' @param indicador Indicador, por código, número o nombre.
#' @param subtitulo_nombre Si es `FALSE`, el título usa el código del indicador.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_media(2025, "EDU2", regiones = "gr_sur", promedio_nacional = TRUE)
#' }
#' @export
indc_media <- function(edicion = NULL,
                       indicador,
                       regiones = "ALL",
                       usar_codigos = TRUE,
                       esquema = c("binario", "divergente", "semaforo",
                                   "region", "monocromo"),
                       color_arriba = "#0B5E90",
                       color_abajo = "#A0134F",
                       paleta_region = c("incorer", "ipe", "okabe_ito",
                                         "viridis"),
                       color_mono = "#7486EE",
                       mostrar_leyenda = FALSE,
                       subtitulo_nombre = TRUE,
                       promedio_nacional = FALSE) {
  if (missing(indicador)) indicador <- NULL
  edicion <- .una_edicion(edicion)
  esquema <- .elegir(esquema, .esquemas)
  paleta_region <- .elegir(paleta_region, .paletas_discretas)
  ind <- .un_indicador(indicador, usar_codigos)
  df <- .datos("puntaje", edicion, NULL, ind, regiones, usar_codigos)
  df$texto <- .formato_valor(df$valor, .puntaje)
  prom <- .promedio(df, promedio_nacional, edicion, NULL, ind)
  .g_media(df, prom$valor, prom$texto,
           if (isTRUE(subtitulo_nombre)) .nombre_indicador(ind) else ind,
           paste0("Puntaje del indicador, INCORE ", edicion), esquema,
           color_arriba, color_abajo, paleta_region, color_mono,
           mostrar_leyenda)
}

#' Radar de los indicadores de un pilar
#'
#' @inheritParams general_radar
#' @param pilar Pilar, por código o nombre. Se puede omitir si `indicadores`
#'   nombra los indicadores.
#' @param indicadores `"ALL"` o un vector con al menos tres indicadores.
#' @param etiquetas_indicadores `"nombre"` o `"codigo"`.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_radar(2025, "EDU", regiones = c("AQP", "LOR"))
#' }
#' @export
indc_radar <- function(edicion = NULL,
                       pilar,
                       indicadores = "ALL",
                       regiones = "AUTO3",
                       usar_codigos = TRUE,
                       etiquetas_indicadores = c("nombre", "codigo"),
                       max_regiones = 6,
                       alpha = 0.12,
                       paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                       mostrar_puntos = TRUE) {
  if (missing(pilar)) pilar <- NULL
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  etiquetas_indicadores <- .elegir(etiquetas_indicadores,
                                   c("nombre", "codigo"))
  pilar <- .pilar_de(pilar, indicadores, usar_codigos)
  codigos <- .indicadores_pilar(indicadores, pilar, usar_codigos)
  auto <- is.null(regiones) || identical(regiones, "AUTO3")
  df <- .datos("puntaje", edicion, pilar, codigos,
               if (auto) "ALL" else regiones, usar_codigos)
  df$eje <- df$ind_cod
  if (auto) {
    elegidas <- .auto3(.un_valor(df))
    df <- df[df$region %in% elegidas, ]
    df <- df[order(match(df$region, elegidas)), ]
  }
  nombres <- if (etiquetas_indicadores == "nombre") {
    .cortar(.nombre_indicador(codigos), 20)
  } else {
    codigos
  }
  .g_radar(df, stats::setNames(nombres, codigos), .nombre_pilar(pilar),
           paste0("Puntaje por indicador (0 a 10), INCORE ", edicion), paleta,
           alpha, mostrar_puntos, max_regiones)
}

#' Mapa de calor de indicadores
#'
#' @inheritParams general_heatmap
#' @param modo `"indicadores"` compara los indicadores de un pilar en una
#'   edición. `"tiempo"` sigue un indicador en varias ediciones.
#' @param pilar Pilar, para el modo `"indicadores"`.
#' @param indicador Indicador, para el modo `"tiempo"`.
#' @param edicion Edición, para el modo `"indicadores"`. Si se omite, se usa la más
#'   reciente.
#' @param ediciones Ediciones, para el modo `"tiempo"`. Si se omiten, se usan
#'   todas.
#' @param ordenar Orden de las regiones: `"ninguno"` es alfabético,
#'   `"por_ultimo"` usa la última columna y `"por_promedio"`, el promedio de
#'   todas.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_heatmap(pilar = "SAL", edicion = 2025, ordenar = "por_promedio")
#' indc_heatmap("tiempo", indicador = "SAL2", ediciones = 2016:2025)
#' }
#' @export
indc_heatmap <- function(modo = c("indicadores", "tiempo"),
                         pilar = NULL,
                         indicador = NULL,
                         edicion = NULL,
                         ediciones = NULL,
                         regiones = "ALL",
                         usar_codigos = TRUE,
                         ordenar = c("ninguno", "por_ultimo", "por_promedio"),
                         paleta = c("incorer", "blues", "greens", "viridis",
                                    "cividis", "magma", "divergente"),
                         anotar = FALSE,
                         mostrar_leyenda = TRUE) {
  modo <- .elegir(modo, c("indicadores", "tiempo"))
  ordenar <- .elegir(ordenar, c("ninguno", "por_ultimo", "por_promedio"))
  paleta <- .elegir(paleta, .paletas_continuas)
  if (modo == "indicadores") {
    edicion <- .una_edicion(edicion)
    pilar <- .un_pilar(pilar, usar_codigos)
    codigos <- .indicadores_pilar("ALL", pilar)
    df <- .datos("puntaje", edicion, pilar, codigos, regiones, usar_codigos)
    df$columna <- factor(.cortar(.nombre_indicador(df$ind_cod), 14),
                         .cortar(.nombre_indicador(codigos), 14))
    titulo <- .nombre_pilar(pilar)
    subtitulo <- paste0("Puntaje por indicador, INCORE ", edicion)
  } else {
    ediciones <- .varias_ediciones(ediciones, 2L)
    ind <- .resolver_indicador(indicador, pilar, usar_codigos)
    df <- .datos("puntaje", ediciones, NULL, ind, regiones, usar_codigos)
    df$columna <- factor(df$edicion, levels = ediciones)
    titulo <- .nombre_indicador(ind)
    subtitulo <- paste0(
      "Puntaje del indicador, ",
      .con_edicion(unique(df$edicion[!is.na(df$valor)]))
    )
  }
  p <- .g_calor(df, titulo, subtitulo, paleta, ordenar, anotar, mostrar_leyenda)
  if (modo == "indicadores") {
    p <- p + ggplot2::theme(
      axis.text.x = ggplot2::element_text(size = ggplot2::rel(0.75))
    )
  }
  p
}

#' Evolución de los indicadores de un pilar
#'
#' `indc_largo()` usa el puntaje de 0 a 10 y `valor_largo()`, el valor en su
#' unidad original. Cada indicador ocupa un panel.
#'
#' En `valor_largo()` cada panel tiene su propia escala, porque las unidades son
#' distintas.
#'
#' @inheritParams general_largo
#' @param pilar Pilar, por código o nombre. Se puede omitir si `indicadores`
#'   nombra los indicadores.
#' @param indicadores `"ALL"` o un vector de códigos, números o nombres.
#' @param facetear Si es `FALSE`, los indicadores comparten un panel y se
#'   distinguen por el tipo de línea. `valor_largo()` solo lo permite si los
#'   indicadores tienen la misma unidad.
#' @param facet_label_nombre Si es `FALSE`, los paneles llevan el código del
#'   indicador.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_largo(2016:2025, "EDU", regiones = c("AQP", "CUS", "LOR"))
#' valor_largo(2016:2025, "SAL", indicadores = c("SAL1", "SAL2"),
#'             regiones = "gr_sur", resaltar = "Puno")
#' }
#' @export
indc_largo <- function(ediciones = NULL,
                       pilar,
                       indicadores = "ALL",
                       regiones = "ALL",
                       usar_codigos = TRUE,
                       facetear = TRUE,
                       facet_label_nombre = TRUE,
                       paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                       mostrar_puntos = TRUE,
                       resaltar = NULL) {
  if (missing(pilar)) pilar <- NULL
  .largo_indicadores("puntaje", .varias_ediciones(ediciones, 2L), pilar,
                     indicadores, regiones, usar_codigos, facetear,
                     facet_label_nombre, paleta, mostrar_puntos, resaltar)
}

#' @rdname indc_largo
#' @param label_indicador `"nombre"` o `"codigo"`, para el título de los paneles.
#' @export
valor_largo <- function(ediciones = NULL,
                        pilar,
                        indicadores = "ALL",
                        regiones = "ALL",
                        usar_codigos = TRUE,
                        facetear = TRUE,
                        paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                        mostrar_puntos = TRUE,
                        label_indicador = c("nombre", "codigo"),
                        resaltar = NULL) {
  if (missing(pilar)) pilar <- NULL
  label_indicador <- .elegir(label_indicador, c("nombre", "codigo"))
  .largo_indicadores("valor", .varias_ediciones(ediciones, 2L), pilar,
                     indicadores, regiones, usar_codigos, facetear,
                     label_indicador == "nombre", paleta, mostrar_puntos,
                     resaltar)
}

.largo_indicadores <- function(tipo, ediciones, pilar, indicadores, regiones,
                               usar_codigos, facetear, con_nombre, paleta,
                               puntos, resaltar) {
  paleta <- .elegir(paleta, .paletas_discretas)
  pilar <- .pilar_de(pilar, indicadores, usar_codigos)
  codigos <- .indicadores_pilar(indicadores, pilar, usar_codigos)
  df <- .datos(tipo, ediciones, pilar, codigos, regiones, usar_codigos)
  valor <- tipo == "valor"
  nombres <- if (isTRUE(con_nombre)) .nombre_indicador(codigos) else codigos
  uno <- length(codigos) == 1
  juntos <- !isTRUE(facetear) && !uno

  unidades <- unique(.unidad_corta(df$unidad))
  if (juntos && valor && length(unidades) > 1) {
    stop("Los indicadores tienen unidades distintas y no pueden compartir un ",
         "panel. Usa facetear = TRUE.", call. = FALSE)
  }
  if (!uno && !juntos) {
    if (valor) {
      cortas <- .unidad_corta(df$unidad[match(codigos, df$ind_cod)])
      # Con porcentajes en todos los paneles, el eje ya lleva el signo.
      if (identical(unidades, "Porcentaje")) cortas[] <- ""
      # La unidad se agrega cuando cabe; la descripción completa está en la base.
      cortas[nchar(cortas) > 40 | is.na(cortas)] <- ""
      nombres <- ifelse(nzchar(cortas), paste0(nombres, " (", tolower(cortas), ")"),
                        nombres)
    }
    df$panel <- factor(nombres[match(df$ind_cod, codigos)], nombres)
  }
  df$indicador_txt <- .cortar(nombres[match(df$ind_cod, codigos)], 30)

  que <- if (!valor) {
    if (uno) "Puntaje del indicador" else "Puntaje por indicador"
  } else if (uno) {
    .unidad_de(df)
  } else {
    "Valor por indicador"
  }
  p <- .g_largo(
    df, ediciones, if (uno) nombres else .nombre_pilar(pilar),
    paste0(que, ", ", .con_edicion(unique(df$edicion[!is.na(df$valor)]))), .nota_fuente(df, tipo), paleta,
    puntos, resaltar, usar_codigos, libre = valor,
    eje = if (!valor) "Puntaje (0 a 10)" else if (juntos) unidades,
    por_indicador = juntos
  )
  if (valor && length(unidades) == 1 && unidades == "Porcentaje") {
    # Reemplaza la escala anterior, y ggplot2 lo avisaría en cada gráfico.
    p <- suppressMessages(
      p + ggplot2::scale_y_continuous(labels = function(x) paste0(x, "%"),
                                      n.breaks = if (length(codigos) > 3) 4 else 5)
    )
  }
  p
}

#' Valores de cada región en los indicadores de un pilar
#'
#' Cada punto es una región. `indc_dispersion()` usa el puntaje de 0 a 10 y
#' muestra un indicador por fila. `valor_dispersion()` usa la unidad original y
#' muestra un indicador por panel, con su propia escala.
#'
#' @inheritParams general_dispersion_pilares
#' @param pilar Pilar, por código o nombre.
#' @param jitter_height Desplazamiento sobre el eje de los datos. Con 0, cada
#'   punto queda en su dato exacto.
#' @param mostrar_leyenda Si es `TRUE`, muestra la leyenda cuando los colores
#'   distinguen regiones.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_dispersion(2025, "INF", resaltar = c("Loreto", "Lima*"))
#' valor_dispersion(2025, "SAL", resaltar = "Puno")
#' }
#' @export
indc_dispersion <- function(edicion = NULL,
                            pilar,
                            regiones = "ALL",
                            usar_codigos = TRUE,
                            paleta = c("incorer", "ipe", "okabe_ito",
                                       "viridis"),
                            mostrar_promedio = TRUE,
                            promedio_shape = 23,
                            promedio_size = 3.5,
                            promedio_color = "#331723",
                            promedio_fill = "white",
                            jitter_width = 0.08,
                            jitter_height = 0,
                            mostrar_leyenda = TRUE,
                            resaltar = NULL) {
  if (missing(pilar)) pilar <- NULL
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  pilar <- .un_pilar(pilar, usar_codigos)
  codigos <- .indicadores_pilar("ALL", pilar)
  df <- .datos("puntaje", edicion, pilar, codigos, regiones, usar_codigos)
  nombres <- .cortar(.nombre_indicador(codigos), 28)
  df$categoria <- factor(nombres[match(df$ind_cod, codigos)], rev(nombres))
  subtitulo <- paste0("Puntaje por indicador, INCORE ", edicion)
  if (isTRUE(mostrar_promedio)) {
    subtitulo <- paste0(subtitulo, ". Rombo: promedio de las regiones")
  }
  .g_puntos(df, .nombre_pilar(pilar), subtitulo, .fuente_ipe(), paleta, resaltar,
            usar_codigos,
            if (isTRUE(mostrar_promedio)) {
              list(shape = promedio_shape, size = promedio_size,
                   color = promedio_color, fill = promedio_fill)
            },
            jitter_width, jitter_height, mostrar_leyenda)
}

#' @rdname indc_dispersion
#' @export
valor_dispersion <- function(edicion = NULL,
                             pilar,
                             regiones = "ALL",
                             usar_codigos = TRUE,
                             paleta = c("incorer", "ipe", "okabe_ito",
                                        "viridis"),
                             jitter_width = 0.08,
                             jitter_height = 0,
                             mostrar_leyenda = TRUE,
                             resaltar = NULL) {
  if (missing(pilar)) pilar <- NULL
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  pilar <- .un_pilar(pilar, usar_codigos)
  codigos <- .indicadores_pilar("ALL", pilar)
  df <- .datos("valor", edicion, pilar, codigos, regiones, usar_codigos)
  df <- .paneles_valor(df, codigos)
  .g_puntos(df, .nombre_pilar(pilar),
            paste0("Valor por indicador, INCORE ", edicion), .nota_fuente(df),
            paleta, resaltar, usar_codigos, NULL, jitter_width, jitter_height,
            mostrar_leyenda, libre = TRUE)
}

# Un panel por indicador, rotulado con su nombre y su unidad completa.
.paneles_valor <- function(df, codigos) {
  codigos <- codigos[codigos %in% df$ind_cod]
  unidad <- df$unidad[match(codigos, df$ind_cod)]
  rotulos <- .cortar(.nombre_indicador(codigos), 42)
  df$panel <- factor(rotulos[match(df$ind_cod, codigos)], rotulos)
  df$unidad_txt <- .cortar(unidad, 52)[match(df$ind_cod, codigos)]
  df$categoria <- df$ind_cod
  df
}

#' Distribución de los indicadores de un pilar
#'
#' `indc_distribucion()` usa el puntaje de 0 a 10. `valor_distribucion()` usa la
#' unidad original y muestra un panel por indicador, con su propia escala.
#'
#' @inheritParams general_distribucion
#' @param pilar Pilar, por código o nombre. Se puede omitir si `indicadores`
#'   nombra los indicadores.
#' @param indicadores `"ALL"` o un vector de códigos, números o nombres.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' indc_distribucion(2025, "SAL", jitter = TRUE)
#' valor_distribucion(2025, "SAL", indicadores = c("SAL1", "SAL2"))
#' }
#' @export
indc_distribucion <- function(edicion = NULL,
                              pilar,
                              indicadores = "ALL",
                              regiones = "ALL",
                              usar_codigos = TRUE,
                              tipo = c("boxplot", "violin"),
                              jitter = FALSE,
                              paleta = c("incorer", "blues", "viridis",
                                         "cividis"),
                              linea_promedio = TRUE,
                              mostrar_leyenda = FALSE) {
  if (missing(pilar)) pilar <- NULL
  .distribucion_indicadores("puntaje", .una_edicion(edicion), pilar,
                            indicadores, regiones, usar_codigos, tipo, jitter,
                            paleta, linea_promedio, mostrar_leyenda, FALSE)
}

#' @rdname indc_distribucion
#' @param incluir_peru Si es `TRUE`, agrega el dato nacional a la distribución.
#' @export
valor_distribucion <- function(edicion = NULL,
                               pilar,
                               indicadores = "ALL",
                               regiones = "ALL",
                               usar_codigos = TRUE,
                               tipo = c("boxplot", "violin"),
                               jitter = FALSE,
                               paleta = c("incorer", "blues", "viridis",
                                          "cividis"),
                               linea_promedio = TRUE,
                               mostrar_leyenda = FALSE,
                               incluir_peru = FALSE) {
  if (missing(pilar)) pilar <- NULL
  .distribucion_indicadores("valor", .una_edicion(edicion), pilar, indicadores,
                            regiones, usar_codigos, tipo, jitter, paleta,
                            linea_promedio, mostrar_leyenda, incluir_peru)
}

.distribucion_indicadores <- function(tipo_dato, edicion, pilar, indicadores,
                                      regiones, usar_codigos, tipo, jitter,
                                      paleta, linea, leyenda, incluir_peru) {
  tipo <- .elegir(tipo, c("boxplot", "violin"))
  paleta <- .elegir(paleta, .paletas_continuas)
  pilar <- .pilar_de(pilar, indicadores, usar_codigos)
  codigos <- .indicadores_pilar(indicadores, pilar, usar_codigos)
  df <- .datos(tipo_dato, edicion, pilar, codigos, regiones, usar_codigos,
               incluir_peru)
  valor <- tipo_dato == "valor"
  if (valor) {
    df <- .paneles_valor(df, codigos)
  } else {
    df$categoria <- .cortar(.nombre_indicador(df$ind_cod), 28)
  }
  .g_distribucion(
    df, .nombre_pilar(pilar),
    paste0(if (valor) "Valor por indicador" else "Puntaje por indicador",
           ", INCORE ", edicion),
    .nota_fuente(df, tipo_dato), tipo, jitter, paleta, linea, leyenda,
    libre = valor
  )
}

#' Distribución de un indicador en varias ediciones
#'
#' Dibuja una curva de densidad por edición con los valores de las regiones, en
#' la unidad original del indicador.
#'
#' @inheritParams parametros
#' @param scale Altura de las curvas. Con valores mayores que 1, se superponen.
#' @param rel_min_height Altura relativa mínima. Las partes más bajas de cada
#'   curva se recortan.
#' @return Un gráfico de ggplot2.
#' @examples
#' \dontrun{
#' valor_ridgeline("EDU2", 2016:2025)
#' }
#' @export
valor_ridgeline <- function(indicador,
                            ediciones,
                            regiones = "ALL",
                            usar_codigos = TRUE,
                            incluir_peru = FALSE,
                            paleta = c("incorer", "ipe", "okabe_ito",
                                       "viridis"),
                            scale = 1.1,
                            rel_min_height = 0.001,
                            mostrar_leyenda = FALSE) {
  .requiere("ggridges", "dibujar curvas por edición")
  if (missing(indicador)) indicador <- NULL
  paleta <- .elegir(paleta, .paletas_discretas)
  ediciones <- .varias_ediciones(ediciones, 2L)
  ind <- .un_indicador(indicador, usar_codigos)
  df <- .un_valor(.datos("valor", ediciones, NULL, ind, regiones, usar_codigos,
                         incluir_peru))
  casos <- table(df$edicion)
  suficientes <- names(casos)[casos >= 3]
  if (!length(suficientes)) {
    stop("Se necesitan al menos tres regiones con datos por edición.",
         call. = FALSE)
  }
  df <- df[df$edicion %in% suficientes, ]
  df$edicion_f <- factor(df$edicion)
  niveles <- levels(df$edicion_f)
  colores <- if (paleta == "incorer") {
    c(rep("#DDE2FC", length(niveles) - 1), .color[["azul"]])
  } else {
    .colores_discretos(length(niveles), paleta)
  }

  ggplot2::ggplot(df, ggplot2::aes(.data$valor, .data$edicion_f,
                                   fill = .data$edicion_f)) +
    ggridges::geom_density_ridges(
      scale = scale, rel_min_height = rel_min_height,
      colour = .color[["oscuro"]], linewidth = 0.5, alpha = 0.92
    ) +
    ggplot2::scale_fill_manual(values = stats::setNames(colores, niveles),
                               name = "Edición") +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.1, 1.2))) +
    ggplot2::labs(
      title = .cortar(.nombre_indicador(ind), 60),
      subtitle = .cortar(paste0(.unidad_de(df), ", ",
                                .con_edicion(as.integer(niveles)))),
      x = NULL, y = NULL, caption = .nota_fuente(df)
    ) +
    tema_incore() +
    ggplot2::theme(legend.position = if (
      isTRUE(mostrar_leyenda) && paleta != "incorer"
    ) "top" else "none")
}
