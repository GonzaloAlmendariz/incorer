#' Informe de una edición
#'
#' Genera un documento con los resultados de las 25 regiones en una edición: el mapa y
#' los puestos, el puntaje por pilar, el cambio desde la edición anterior, la brecha
#' entre regiones y los puestos con otras ponderaciones y otros métodos de cálculo.
#'
#' @inheritParams parametros
#' @param archivo Ruta del documento. Con la extensión `.html` se crea una página
#'   web y con `.docx`, un documento de Word. Si se omite, se crea una página en
#'   la carpeta de trabajo con el año de la edición.
#' @param abrir Si es `TRUE`, abre el documento al terminar.
#' @return La ruta del documento, de forma invisible.
#' @seealso [informe_region()] para el detalle de una región.
#' @family region
#' @examples
#' \dontrun{
#' informe_edicion(2025)
#' informe_edicion(2025, "incore-2025.docx")
#' }
#' @export
informe_edicion <- function(edicion = NULL,
                            archivo = NULL,
                            abrir = interactive()) {
  .requiere("rmarkdown", "generar el informe")
  .requiere("patchwork", "componer los gráficos")

  # ---- Validaciones ----
  edicion <- .una_edicion(edicion)
  if (is.null(archivo)) archivo <- paste0("incore-", edicion, ".html")

  # ---- Documento ----
  .compilar_informe(
    plantilla = "edicion.Rmd",
    archivo   = archivo,
    titulo    = "Índice de Competitividad Regional",
    subtitulo = paste0("INCORE ", edicion, ", resultados de las 25 regiones"),
    pagina    = paste("Índice de Competitividad Regional, INCORE", edicion),
    params    = list(edicion = edicion),
    abrir     = abrir
  )
}

# Edición inmediatamente anterior de la base, o NULL en la primera.
.edicion_previa <- function(edicion) {
  anteriores <- .ediciones_base()
  anteriores <- anteriores[anteriores < edicion]
  if (length(anteriores)) max(anteriores)
}

# Puntaje general de cada región en la edición y en la anterior.
.puestos_edicion <- function(edicion) {
  previa <- .edicion_previa(edicion)
  df <- .puestos_generales(c(previa, edicion)) |>
    dplyr::filter(.data$pilar_cod == "GEN")
  antes <- dplyr::filter(df, .data$edicion %in% previa)
  ahora <- dplyr::filter(df, .data$edicion == .env$edicion) |>
    dplyr::arrange(.data$puesto)
  i <- match(ahora$region, antes$region)
  dplyr::mutate(ahora,
                valor_previo  = antes$valor[i],
                puesto_previo = antes$puesto[i],
                cambio        = .data$valor - .data$valor_previo)
}

# Cifras de la cabecera, con su rótulo.
.cifras_edicion <- function(edicion) {
  df <- .puestos_edicion(edicion)
  extremo <- function(x) {
    paste0(.enumerar(df$region[df$valor == x]), ", ",
           if (x == max(df$valor)) "puntaje más alto" else "puntaje más bajo")
  }
  cifras <- data.frame(
    cifra  = sprintf("%.2f", c(max(df$valor), min(df$valor), mean(df$valor))),
    rotulo = c(extremo(max(df$valor)), extremo(min(df$valor)),
               paste("Promedio simple de las", nrow(df), "regiones"))
  )
  if (is.null(.edicion_previa(edicion))) return(cifras)
  rbind(cifras, data.frame(
    cifra  = .con_signo(mean(df$cambio, na.rm = TRUE)),
    rotulo = paste("Cambio del promedio desde la edición", .edicion_previa(edicion))
  ))
}

# Oraciones del informe -------------------------------------------------------------

.texto_edicion <- function(edicion) {
  df      <- .puestos_edicion(edicion)
  previa  <- .edicion_previa(edicion)
  primeras <- utils::head(df$region, 3)
  ultimas  <- utils::tail(df$region, 3)
  texto <- paste0(
    "Los puntajes generales más altos son los de ", .enumerar(primeras),
    ". Los más bajos son los de ", .enumerar(ultimas), "."
  )
  if (is.null(previa)) return(texto)
  sube <- sum(df$cambio >= 0.005, na.rm = TRUE)
  baja <- sum(df$cambio <= -0.005, na.rm = TRUE)
  mueve <- sum(df$puesto != df$puesto_previo, na.rm = TRUE)
  regiones <- function(n) {
    if (n == nrow(df)) return(paste("las", n, "regiones"))
    if (n == 0) "ninguna región" else paste(n, if (n == 1) "región" else "regiones")
  }
  sentido <- if (!baja || !sube) {
    paste("el puntaje", if (sube) "subió en" else "bajó en", regiones(max(sube, baja)))
  } else {
    paste("el puntaje subió en", regiones(sube), "y bajó en", baja)
  }
  paste0(
    texto, " Desde la edición ", previa, ", ", sentido, ". ",
    if (mueve) {
      paste0(if (mueve == 1) "Cambió" else "Cambiaron", " de puesto ", regiones(mueve), ".")
    } else {
      "Ninguna región cambió de puesto."
    }
  )
}

# Región con el puntaje más alto y más bajo de cada pilar.
.extremos_pilares <- function(edicion) {
  df <- .puestos_generales(edicion)
  filas <- lapply(.pilares, function(p) {
    x <- dplyr::filter(df, .data$pilar_cod == p)
    quien <- function(v) {
      paste0(.enumerar(x$region[abs(x$valor - v) < 1e-9]), " (", sprintf("%.2f", v), ")")
    }
    data.frame(Pilar = .nombre_pilar(p), Promedio = sprintf("%.2f", mean(x$valor)),
               alto = quien(max(x$valor)), bajo = quien(min(x$valor)))
  })
  salida <- dplyr::bind_rows(filas)
  names(salida)[3:4] <- c("Puntaje más alto", "Puntaje más bajo")
  salida
}

.texto_cambio_edicion <- function(edicion) {
  df     <- .puestos_edicion(edicion)
  previa <- .edicion_previa(edicion)
  df     <- dplyr::filter(df, !is.na(.data$cambio))
  mayor  <- df[which.max(df$cambio), ]
  menor  <- df[which.min(df$cambio), ]
  fuentes   <- fuentes_indicadores(ediciones = edicion)
  repetidos <- fuentes$indicador[fuentes$repite_anterior %in% TRUE]
  paste0(
    if (mayor$cambio > 0) "El mayor aumento es el de " else "La menor reducción es la de ",
    mayor$region, " (", .con_signo(mayor$cambio), ") y ",
    if (menor$cambio < 0) "la mayor reducción, la de " else "el menor, el de ",
    menor$region, " (", .con_signo(menor$cambio), ").",
    if (length(repetidos)) {
      paste0(" Todas las regiones repiten el valor anterior, sin una medición nueva en ",
             edicion, ", en ", .enumerar(repetidos), ".")
    }
  )
}

.texto_indicadores_edicion <- function(edicion) {
  previa <- .edicion_previa(edicion)
  df     <- .puestos_edicion(edicion)
  x      <- cambio_indicadores(previa, edicion)
  nuevos <- x$aporte[x$nombre == .lista_distinta]
  total  <- sum(x$aporte)
  x      <- x[x$nombre != .lista_distinta, ]
  mayor  <- if (total >= 0) x[1, ] else x[nrow(x), ]
  paste0(
    "El puntaje general promedio de las regiones pasó de ",
    sprintf("%.2f en %d a %.2f en %d", mean(df$valor_previo), previa, mean(df$valor),
            edicion), ". El indicador que más explica ese cambio es ",
    mayor$nombre, " (", .con_signo(mayor$aporte, 3), "). El aporte se mide en puntos ",
    "del puntaje general.",
    if (length(nuevos) && abs(nuevos) >= 0.0005) {
      paste0(" Los indicadores que entraron o salieron del índice explican ",
             .con_signo(nuevos, 3), " puntos.")
    },
    " La mejora y el retroceso se refieren al puntaje de cada indicador. ",
    "Es un cálculo propio, no del IPE, y no indica la causa del cambio."
  )
}

# Los cinco indicadores que más suman y los cinco que más restan al promedio.
.tabla_indicadores_edicion <- function(edicion) {
  x    <- cambio_indicadores(.edicion_previa(edicion), edicion)
  x    <- x[x$nombre != .lista_distinta, ]
  suma <- utils::head(x[x$aporte >= 0.0005, ], 5)
  resta <- utils::tail(x[x$aporte <= -0.0005, ], 5)
  x    <- rbind(suma, resta)
  data.frame(Indicador = x$nombre, Aporte = .con_signo(x$aporte, 3),
             `Regiones que mejoran` = x$suben, `Regiones que retroceden` = x$bajan,
             check.names = FALSE)
}

.texto_brecha_edicion <- function(ediciones) {
  x <- brecha_regiones(ediciones)
  general <- x[x$codigo == "GEN", ]
  general <- general[c(1, nrow(general)), ]
  pilares <- x[x$codigo != "GEN" & x$edicion == max(ediciones), ]
  ancho   <- pilares[which.max(pilares$brecha), ]
  paste0(
    "La brecha es la diferencia entre el promedio de las cinco regiones con mayor ",
    "puntaje y el de las cinco con menor puntaje. En el puntaje general es de ",
    sprintf("%.2f puntos en %d y era de %.2f en %d. ", general$brecha[2],
            general$edicion[2], general$brecha[1], general$edicion[1]),
    "El pilar con la mayor brecha es ", ancho$nombre, sprintf(" (%.2f). ", ancho$brecha),
    "Los puntajes se calculan con los ", general$indicadores[2], " indicadores que ",
    "tienen dato en todas las ediciones, por lo que pueden diferir de los publicados. ",
    "Es un cálculo propio, no del IPE."
  )
}

.texto_ponderacion_edicion <- function(edicion) {
  x <- rango_puestos(edicion)
  fijas  <- x$region[x$puesto_mejor == x$puesto_menor]
  amplio <- x$puesto_menor - x$puesto_mejor
  mayor  <- x[which.max(amplio), ]
  paste0(
    "En el INCORE los seis pilares tienen la misma ponderación. Si cada pilar pesara ",
    "0.5, 1 o 1.5, ",
    if (!length(fijas)) {
      "ninguna región conservaría su puesto en todas las combinaciones"
    } else {
      paste0(if (length(fijas) == 1) "solo " else "", .enumerar(fijas),
             if (length(fijas) == 1) " conservaría" else " conservarían",
             " su puesto en todas las combinaciones")
    },
    ". El rango más amplio es el de ", mayor$region, ", del puesto ",
    mayor$puesto_mejor, " al ", mayor$puesto_menor, ". Es un cálculo propio y no ",
    "incluye el error de muestreo de las encuestas."
  )
}

# Tablas y gráficos del informe -----------------------------------------------------

.tabla_puestos <- function(edicion) {
  df <- .puestos_edicion(edicion)
  gen <- .puestos_generales(edicion)
  tabla <- data.frame(Puesto = df$puesto, `Región` = df$region,
                      General = sprintf("%.2f", df$valor), check.names = FALSE)
  previa <- .edicion_previa(edicion)
  if (!is.null(previa)) tabla[[paste("Puesto", previa)]] <- df$puesto_previo
  for (p in .pilares) {
    x <- gen[gen$pilar_cod == p, ]
    tabla[[.nombre_pilar(p)]] <- sprintf("%.2f", x$valor[match(df$region, x$region)])
  }
  tabla
}

.html_puestos <- function(edicion) {
  tabla <- .tabla_puestos(edicion)
  tabla <- tabla[c(2, 1, seq_along(tabla)[-(1:2)])]
  tabla[[1]] <- .html(tabla[[1]])
  .html_tabla(tabla, "similares puestos")
}

.html_cabecera_edicion <- function(edicion) {
  cifras <- .cifras_edicion(edicion)
  .html_encabezado("Índice de Competitividad Regional",
                   paste0("INCORE ", edicion, ", resultados de las 25 regiones"), cifras)
}

.sin_titulos <- function(grafico) {
  grafico + ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL)
}
