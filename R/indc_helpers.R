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
