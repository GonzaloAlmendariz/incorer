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

# Nombre o código del indicador, según `label_indicador`.
.rotulo_indicador <- function(codigo, label_indicador = "nombre") {
  if (label_indicador == "nombre") .nombre_indicador(codigo) else codigo
}

.subtitulo_indicador <- function(df, tipo, edicion) {
  medida <- if (tipo == "puntaje") "Puntaje del indicador" else .unidad_de(df)
  paste0(medida, ", INCORE ", edicion)
}

.ediciones_con_dato <- function(df) unique(df$edicion[!is.na(df$valor)])

# 1 si un valor mayor es un mejor resultado en el índice y -1 si es uno peor.
.sentido_indicador <- function(indicador, ediciones) {
  pendiente <- .calcular_escala(.puntaje_y_valor(ediciones)) |>
    dplyr::filter(.data$ind_cod == indicador) |>
    dplyr::pull("pendiente")
  if (length(pendiente)) sign(pendiente[1]) else 1
}

# Agrega a cada nombre su unidad, si cabe en el rótulo del panel.
.con_unidad <- function(nombres, codigos, df) {
  cortas <- .unidad_corta(df$unidad[match(codigos, df$ind_cod)])
  # Con porcentajes en todos los paneles, el eje ya lleva el signo.
  if (all(.unidad_corta(df$unidad) == "Porcentaje")) return(nombres)
  dplyr::if_else(is.na(cortas) | nchar(cortas) > 40, nombres,
                 paste0(nombres, " (", tolower(cortas), ")"))
}

.barras_indicador <- function(tipo, edicion, pilar, indicador, regiones,
                              usar_codigos, incluir_peru, paleta, leyenda,
                              resaltar, label_indicador) {

  # ---- Validaciones ----
  paleta <- .elegir(paleta, .paletas_discretas)
  ind    <- .resolver_indicador(indicador, pilar, usar_codigos)

  # ---- Datos: un dato por región, con su etiqueta ----
  df <- .datos(
    tipo         = tipo,
    ediciones    = edicion,
    indicador    = ind,
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru
  )
  df$texto   <- .formato_valor(df$valor, .unidad_de(df))
  es_puntaje <- tipo == "puntaje"

  # ---- Gráfico ----
  .g_barras(
    df,
    titulo       = .rotulo_indicador(ind, label_indicador),
    subtitulo    = .subtitulo_indicador(df, tipo, edicion),
    nota         = .nota_fuente(df, tipo),
    paleta       = paleta,
    leyenda      = leyenda,
    resaltar     = resaltar,
    usar_codigos = usar_codigos,
    limites      = if (es_puntaje) c(0, 10),
    eje          = if (es_puntaje) .eje_puntaje
  )
}

.media_indicador <- function(tipo, edicion, indicador, regiones, usar_codigos,
                             promedio_nacional, esquema, color_arriba,
                             color_abajo, paleta_region, color_mono, leyenda,
                             label_indicador, resaltar) {

  # ---- Validaciones ----
  paleta_region <- .elegir(paleta_region, .paletas_discretas)
  ind           <- .un_indicador(indicador, usar_codigos)

  # ---- Datos y promedio ----
  df <- .datos(
    tipo         = tipo,
    ediciones    = edicion,
    indicador    = ind,
    regiones     = regiones,
    usar_codigos = usar_codigos
  )
  df$texto <- .formato_valor(df$valor, .unidad_de(df))
  promedio <- .promedio(df, promedio_nacional, tipo, edicion, NULL, ind)

  # ---- Colores: en la unidad original dependen del sentido del indicador ----
  if (tipo == "valor" && .sentido_indicador(ind, edicion) < 0) {
    colores      <- c(color_abajo, color_arriba)
    color_arriba <- colores[1]
    color_abajo  <- colores[2]
  }

  # ---- Gráfico ----
  .g_media(
    df,
    promedio      = promedio,
    titulo        = .rotulo_indicador(ind, label_indicador),
    subtitulo     = .subtitulo_indicador(df, tipo, edicion),
    nota          = .nota_fuente(df, tipo),
    esquema       = esquema,
    color_arriba  = color_arriba,
    color_abajo   = color_abajo,
    paleta_region = paleta_region,
    color_mono    = color_mono,
    leyenda       = leyenda,
    resaltar      = resaltar,
    usar_codigos  = usar_codigos,
    unidad        = if (tipo == "puntaje") .puntaje else .unidad_de(df)
  )
}

.dispersion_indicadores <- function(tipo, edicion, pilar, indicadores, regiones,
                                    usar_codigos, paleta, promedio, ancho, alto,
                                    leyenda, resaltar) {

  # ---- Validaciones ----
  paleta  <- .elegir(paleta, .paletas_discretas)
  pilar   <- .pilar_de(pilar, indicadores, usar_codigos)
  codigos <- .indicadores_pilar(indicadores, pilar, usar_codigos)

  # ---- Datos: una fila o un panel por indicador ----
  df <- .datos(
    tipo         = tipo,
    ediciones    = edicion,
    pilar        = pilar,
    indicador    = codigos,
    regiones     = regiones,
    usar_codigos = usar_codigos
  )
  es_valor <- tipo == "valor"
  if (es_valor) {
    df <- .paneles_valor(df, codigos)
  } else {
    nombres <- .cortar(.nombre_indicador(codigos), 28)
    df$categoria <- factor(nombres[match(df$ind_cod, codigos)], levels = rev(nombres))
  }

  # ---- Gráfico ----
  medida <- if (es_valor) "Valor por indicador" else "Puntaje por indicador"
  .g_puntos(
    df,
    titulo       = .nombre_pilar(pilar),
    subtitulo    = paste0(medida, ", INCORE ", edicion),
    nota         = .nota_fuente(df, tipo),
    paleta       = paleta,
    resaltar     = resaltar,
    usar_codigos = usar_codigos,
    promedio     = promedio,
    ancho        = ancho,
    alto         = alto,
    leyenda      = leyenda,
    libre        = es_valor
  )
}

.mapa_indicador <- function(tipo, edicion, indicador, pilar, regiones,
                            usar_codigos, mapa_sf, paleta, simplificar, zoom,
                            expand_zoom, etiquetas, label_indicador, resaltar) {

  # ---- Validaciones ----
  paleta    <- .elegir(paleta, .paletas_continuas)
  etiquetas <- .elegir(etiquetas, .etiquetas_mapa)
  ind       <- .resolver_indicador(indicador, pilar, usar_codigos)

  # ---- Datos ----
  df <- .datos(
    tipo         = tipo,
    ediciones    = edicion,
    indicador    = ind,
    regiones     = regiones,
    usar_codigos = usar_codigos
  )

  # ---- Escala de color ----
  unidad <- .unidad_de(df)
  corta  <- .unidad_corta(unidad)
  if (tipo == "puntaje") {
    limites       <- c(0, 10)
    titulo_escala <- .eje_puntaje
  } else {
    limites       <- .limites_valor(df$valor)
    # Una unidad sin nombre corto ya está completa en el subtítulo.
    titulo_escala <- if (corta != unidad) corta
  }

  # ---- Gráfico ----
  .g_mapa(
    df,
    titulo        = .rotulo_indicador(ind, label_indicador),
    subtitulo     = .subtitulo_indicador(df, tipo, edicion),
    nota          = .nota_fuente(df, tipo),
    paleta        = paleta,
    limites       = limites,
    titulo_escala = titulo_escala,
    unidad        = unidad,
    mapa_sf       = mapa_sf,
    simplificar   = simplificar,
    zoom          = zoom,
    expand_zoom   = expand_zoom,
    etiquetas     = etiquetas,
    resaltar      = resaltar,
    usar_codigos  = usar_codigos
  )
}

.largo_indicadores <- function(tipo, ediciones, pilar, indicadores, regiones,
                               usar_codigos, facetear, label_indicador, paleta,
                               puntos, resaltar) {

  # ---- Validaciones ----
  paleta  <- .elegir(paleta, .paletas_discretas)
  pilar   <- .pilar_de(pilar, indicadores, usar_codigos)
  codigos <- .indicadores_pilar(indicadores, pilar, usar_codigos)

  # ---- Datos ----
  df <- .datos(
    tipo         = tipo,
    ediciones    = ediciones,
    pilar        = pilar,
    indicador    = codigos,
    regiones     = regiones,
    usar_codigos = usar_codigos
  )
  es_valor <- tipo == "valor"
  unidades <- unique(.unidad_corta(df$unidad))

  # ---- Distribución: un indicador, varios en un panel o un panel para cada uno ----
  uno    <- length(codigos) == 1L
  juntos <- !isTRUE(facetear) && !uno
  if (juntos && es_valor && length(unidades) > 1L) {
    stop("Los indicadores tienen unidades distintas y no pueden compartir un ",
         "panel. Usa facetear = TRUE.", call. = FALSE)
  }

  # ---- Rótulos de los indicadores ----
  nombres <- .rotulo_indicador(codigos, label_indicador)
  if (!uno && !juntos) {
    if (es_valor) nombres <- .con_unidad(nombres, codigos, df)
    df$panel <- factor(nombres[match(df$ind_cod, codigos)], levels = nombres)
  }
  df$indicador_txt <- .cortar(nombres[match(df$ind_cod, codigos)], 30)

  # ---- Subtítulo ----
  medida <- dplyr::case_when(
    !es_valor & uno  ~ "Puntaje del indicador",
    !es_valor        ~ "Puntaje por indicador",
    uno              ~ .unidad_de(df),
    TRUE             ~ "Valor por indicador"
  )

  # ---- Gráfico ----
  p <- .g_largo(
    df,
    ediciones     = ediciones,
    titulo        = if (uno) nombres else .nombre_pilar(pilar),
    subtitulo     = paste0(medida, ", ", .con_edicion(.ediciones_con_dato(df))),
    nota          = .nota_fuente(df, tipo),
    paleta        = paleta,
    puntos        = puntos,
    resaltar      = resaltar,
    usar_codigos  = usar_codigos,
    libre         = es_valor,
    pedidas       = regiones,
    eje           = if (!es_valor) .eje_puntaje else if (juntos) unidades,
    por_indicador = juntos
  )
  if (es_valor && identical(unidades, "Porcentaje")) {
    # Reemplaza la escala anterior, y ggplot2 lo avisaría en cada gráfico.
    p <- suppressMessages(
      p + ggplot2::scale_y_continuous(
        labels   = function(x) paste0(x, "%"),
        n.breaks = if (length(codigos) > 3) 4 else 5
      )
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

.distribucion_indicadores <- function(tipo, edicion, pilar, indicadores,
                                      regiones, usar_codigos, diagrama, jitter,
                                      paleta, linea, leyenda, resaltar,
                                      incluir_peru = FALSE) {

  # ---- Validaciones ----
  paleta  <- .elegir(paleta, .paletas_continuas)
  pilar   <- .pilar_de(pilar, indicadores, usar_codigos)
  codigos <- .indicadores_pilar(indicadores, pilar, usar_codigos)

  # ---- Datos ----
  df <- .datos(
    tipo         = tipo,
    ediciones    = edicion,
    pilar        = pilar,
    indicador    = codigos,
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru
  )
  es_valor <- tipo == "valor"
  if (es_valor) {
    df <- .paneles_valor(df, codigos)
  } else {
    df <- dplyr::mutate(df, categoria = .cortar(.nombre_indicador(.data$ind_cod), 28))
  }

  # ---- Gráfico ----
  medida <- if (es_valor) "Valor por indicador" else "Puntaje por indicador"
  .g_distribucion(
    df,
    titulo       = .nombre_pilar(pilar),
    subtitulo    = paste0(medida, ", INCORE ", edicion),
    nota         = .nota_fuente(df, tipo),
    tipo         = diagrama,
    jitter       = jitter,
    paleta       = paleta,
    linea        = linea,
    leyenda      = leyenda,
    resaltar     = resaltar,
    usar_codigos = usar_codigos,
    libre        = es_valor
  )
}
