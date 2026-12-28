# Puntajes de los indicadores que cuadran con el puntaje general. Si los pilares
# publicados no cuadran con él, algún indicador se publicó con otra escala.
.puntajes_coherentes <- function(edicion) {
  if (is.null(.pilares_coherentes(edicion)$ajustado)) .puntaje_y_valor(edicion) else
    .puntajes_una_escala(edicion)
}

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

# Puntajes de los indicadores en una matriz de regiones por indicadores.
.matriz_puntajes <- function(edicion) {
  df <- .puntajes_coherentes(edicion)
  df <- df[!is.na(df$puntaje), ]
  regiones <- intersect(catalogo_region()$nombre, df$region)
  codigos <- intersect(catalogo_indicadores()$codigo, df$ind_cod)
  m <- matrix(NA_real_, length(regiones), length(codigos),
              dimnames = list(regiones, codigos))
  m[cbind(match(df$region, regiones), match(df$ind_cod, codigos))] <- df$puntaje
  m
}

.por_pilar <- function(m) {
  pilar <- substr(colnames(m), 1, 3)
  vapply(intersect(.pilares, pilar), function(p) {
    rowMeans(m[, pilar == p, drop = FALSE], na.rm = TRUE)
  }, numeric(nrow(m)))
}

# Puntaje de cada región en los seis pilares. Si un pilar publicado no cuadra con
# el puntaje general, por usar otra escala, se obtiene del general y de los demás.
# Así, con pesos iguales el resultado es el puntaje general publicado.
.pilares_coherentes <- function(edicion) {
  df <- .datos("puntaje", edicion, NULL, "GEN")
  regiones <- catalogo_region()$nombre
  regiones <- regiones[regiones %in% df$region & regiones != "Perú"]
  de <- function(codigo) {
    x <- df[df$pilar_cod == codigo, ]
    x$valor[match(regiones, x$region)]
  }
  puntajes <- vapply(.pilares, de, numeric(length(regiones)))
  general <- de("GEN")
  incompletas <- is.na(general) | !stats::complete.cases(puntajes)
  if (any(incompletas)) {
    stop("Faltan puntajes de pilares en ", edicion, " para ",
         paste(regiones[incompletas], collapse = ", "), ".", call. = FALSE)
  }
  sobra <- general * length(.pilares) - rowSums(puntajes)
  ajustado <- NULL
  if (any(abs(sobra) > 1e-4)) {
    otras <- .otra_escala(.calcular_escala(.puntaje_y_valor()))
    otras <- sub(" .*", "", otras[sub(".* ", "", otras) == edicion])
    dic <- catalogo_indicadores()
    pilar <- unique(dic$pilar_cod[dic$codigo %in% otras])
    if (length(pilar) == 1) {
      puntajes[, pilar] <- puntajes[, pilar] + sobra
      ajustado <- pilar
    }
  }
  rownames(puntajes) <- regiones
  list(puntajes = puntajes, general = general, ajustado = ajustado)
}

.puesto <- function(x) {
  # Los puntajes que solo difieren por el redondeo de la máquina empatan.
  vapply(x, function(v) sum(x > v + 1e-9) + 1L, integer(1), USE.NAMES = FALSE)
}
