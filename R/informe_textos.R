.texto_cambio <- function(region, desde, hasta) {
  x <- cambio_region(desde, hasta, region)
  general <- x[1, ]
  lista_nueva <- sum(x$aporte[x$nombre == .lista_distinta])
  x <- x[x$nivel == "Indicador" & x$nombre != .lista_distinta, ]
  # Un aporte menor de media milésima se lee como cero.
  lista <- function(y, signo) {
    y <- y[signo * y$aporte >= 0.0005, ]
    y <- utils::head(y[order(-signo * y$aporte), ], 3)
    .enumerar(paste0(y$nombre, " (", .con_signo(y$aporte, 3), ")"))
  }
  frase <- function(verbo, y) {
    if (nzchar(y)) paste0(" Los indicadores que m\u00e1s ", verbo, ": ", y, ".") else ""
  }
  repetidos <- x$nombre[x$situacion %in% "Dato repetido"]
  paste0(
    "El puntaje general de ", region, " pas\u00f3 de ",
    sprintf("%.2f en %d a %.2f en %d.", general$puntaje_desde, desde,
            general$puntaje_hasta, hasta),
    frase("sumaron", lista(x, 1)), frase("restaron", lista(x, -1)),
    "\n\nEl aporte se mide en puntos del puntaje general.",
    if (abs(lista_nueva) >= 0.0005) {
      paste0(" Los indicadores que entraron o salieron del \u00edndice explican ",
             .con_signo(lista_nueva, 3), " puntos.")
    },
    if (length(repetidos)) {
      paste0(" Sin una medici\u00f3n nueva en ", hasta, ": ", .enumerar(repetidos), ".")
    },
    " El reparto es un c\u00e1lculo propio, no del IPE, y no indica la causa del cambio."
  )
}

.g_aportes_informe <- function(region, desde, hasta) {
  general_aportes(desde, hasta, region) +
    ggplot2::labs(title = NULL, subtitle = NULL, caption = NULL)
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

# Rango de una región en palabras y su gráfico, para informe_region().
.texto_rango <- function(region, edicion, variacion = 0.5) {
  x <- rango_puestos(edicion, variacion)
  x <- x[x$region == region, ]
  pesos <- paste0("Si cada pilar pesara ", 1 - variacion, ", 1 o ",
                  1 + variacion, ", ")
  if (x$puesto_mejor == x$puesto_menor) {
    return(paste0(pesos, region, " mantendría el puesto ", x$puesto,
                  " en todas las combinaciones."))
  }
  paste0(pesos, "el puesto de ", region, " iría del ", x$puesto_mejor, " al ",
         x$puesto_menor, ". Conserva el puesto ", x$puesto, " en ",
         round(100 * x$conserva), "% de las combinaciones.")
}

.g_rango_informe <- function(region, edicion, ancho = NULL) {
  g <- general_ponderacion(edicion, resaltar = region) +
    ggplot2::labs(title = NULL, caption = NULL)
  if (is.null(ancho)) return(g)
  subtitulo <- sub(" o ", " o\u00a0", gsub("\\s+", " ", g$labels$subtitle))
  g + ggplot2::labs(subtitle = .cortar(subtitulo, ancho))
}

# Aclaración para una edición anterior a la más reciente de la base.
.texto_ediciones <- function(edicion) {
  ultima <- max(.ediciones_base())
  if (edicion == ultima) return("")
  paste0(
    "Los resultados de ", edicion, " se toman de la base de ", ultima, ". El IPE la ",
    "actualiza con la metodología vigente, por lo que los puestos pueden diferir de los ",
    "del informe que publicó en ", edicion, "."
  )
}
