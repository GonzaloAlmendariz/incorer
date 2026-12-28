#' Informe de una región
#'
#' Genera un documento con las cifras principales de la región, su puntaje y
#' puesto en cada pilar, el detalle de los 42 indicadores y las regiones con un
#' perfil similar.
#'
#' @inheritParams ficha_region
#' @param archivo Ruta del documento. Con la extensión `.html` se crea una página
#'   web y con `.docx`, un documento de Word. Si se omite, se crea una página en
#'   la carpeta de trabajo con el nombre de la región y la edición.
#' @param abrir Si es `TRUE`, abre el documento al terminar.
#' @return La ruta del documento, de forma invisible.
#' @examples
#' \dontrun{
#' informe_region("Cusco", 2025)
#' informe_region("Cusco", 2025, "cusco.docx")
#' }
#' @export
informe_region <- function(region,
                           edicion = NULL,
                           archivo = NULL,
                           usar_codigos = TRUE,
                           abrir = interactive()) {
  .requiere("rmarkdown", "generar el informe")
  .requiere("patchwork", "componer la ficha")
  edicion <- .una_edicion(edicion)
  region <- .una_region(region, usar_codigos)
  if (is.null(archivo)) {
    nombre <- gsub("[^a-z0-9]+", "-", .simplificar(region))
    archivo <- paste0("incore-", edicion, "-", sub("-$", "", nombre), ".html")
  }
  extension <- tolower(tools::file_ext(archivo))
  if (!extension %in% c("html", "docx")) {
    stop("`archivo` debe terminar en .html o .docx.", call. = FALSE)
  }
  carpeta <- normalizePath(dirname(archivo), mustWork = FALSE)
  if (!dir.exists(carpeta)) {
    stop("No existe la carpeta '", dirname(archivo), "'.", call. = FALSE)
  }

  # Se compila en una carpeta temporal porque la del paquete es de solo lectura.
  taller <- tempfile("incorer")
  dir.create(taller)
  on.exit(unlink(taller, recursive = TRUE), add = TRUE)
  carpetas <- system.file(c("informe", "explorador/fuentes"),
                          package = "incorer")
  file.copy(list.files(carpetas, full.names = TRUE), taller)
  datos <- function(...) {
    c(rbind("--metadata", paste0(names(c(...)), "=", c(...))))
  }
  titulo <- paste0(region, ", INCORE ", edicion)
  formato <- if (extension == "html") {
    # El título va en la cabecera del documento, no en la que agrega pandoc.
    rmarkdown::html_document(theme = NULL, css = "informe.css",
                             self_contained = TRUE, mathjax = NULL,
                             highlight = NULL,
                             pandoc_args = datos(pagetitle = titulo))
  } else {
    rmarkdown::word_document(
      reference_docx = "referencia.docx",
      pandoc_args = datos(
        title = region,
        subtitle = paste("Índice de Competitividad Regional, INCORE", edicion)
      )
    )
  }

  # Los gráficos del informe usan siempre las letras del paquete, si se pueden
  # dibujar, sin cambiar las de la sesión.
  previas <- options("incorer.letra", "incorer.letra_titulo",
                     "incorer.tamano_fijo")
  on.exit(options(previas), add = TRUE)
  options(incorer.tamano_fijo = TRUE)
  con_letras <- requireNamespace("ragg", quietly = TRUE) &&
    requireNamespace("systemfonts", quietly = TRUE)
  letras_incore(con_letras)
  rmarkdown::render(
    file.path(taller, "region.Rmd"), output_format = formato,
    output_file = file.path(carpeta, basename(archivo)),
    params = list(region = region, edicion = edicion,
                  dispositivo = if (con_letras) "ragg_png" else "png"),
    envir = new.env(parent = asNamespace("incorer")), quiet = TRUE
  )
  salida <- file.path(carpeta, basename(archivo))
  if (isTRUE(abrir)) utils::browseURL(salida)
  invisible(salida)
}

# Tablas del informe.
.resumen_pilares <- function(region, edicion) {
  anteriores <- .ediciones_base()
  anteriores <- anteriores[anteriores < edicion]
  previa <- if (length(anteriores)) max(anteriores) else NULL
  df <- .puestos_generales(c(previa, edicion))
  df <- df[df$region == region, ]
  codigos <- c("GEN", .pilares)
  ahora <- df[df$edicion == edicion, ]
  ahora <- ahora[match(codigos, ahora$pilar_cod), ]
  tabla <- data.frame(
    Pilar = ifelse(codigos == "GEN", "Puntaje general", .nombre_pilar(codigos)),
    Puntaje = sprintf("%.2f", ahora$valor),
    Promedio = sprintf("%.2f", ahora$promedio),
    Puesto = ahora$puesto
  )
  names(tabla)[3] <- "Promedio regional"
  if (!is.null(previa)) {
    antes <- df[df$edicion == previa, ]
    antes <- antes[match(codigos, antes$pilar_cod), ]
    tabla[[paste("Puntaje", previa)]] <- sprintf("%.2f", antes$valor)
    tabla[[paste("Puesto", previa)]] <- antes$puesto
  }
  tabla
}

.detalle_indicadores <- function(region, edicion, pilar) {
  df <- .perfil_region(region, edicion)
  df <- df[df$pilar_cod == pilar, ]
  data.frame(
    Indicador = .nombre_indicador(df$ind_cod),
    Unidad = df$unidad,
    Valor = .formato_valor(df$valor, df$unidad),
    `Promedio regional` = .formato_valor(df$promedio, df$unidad),
    Puntaje = ifelse(is.na(df$puntaje), "s. d.", sprintf("%.2f", df$puntaje)),
    Puesto = df$puesto,
    check.names = FALSE
  )
}

.html <- function(x) {
  x <- gsub("&", "&amp;", as.character(x), fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

.html_cabecera <- function(region, edicion) {
  cifras <- .cifras_ficha(.datos_ficha(region, edicion))
  paste0(
    "<header class=\"cabecera\"><div><h1>", .html(region), "</h1>",
    "<p>Índice de Competitividad Regional, INCORE ", edicion, "</p>",
    "<p class=\"fuente\">", .html(.fuente_ipe()), "</p>",
    "<dl>", paste0("<div><dt>", .html(cifras$rotulo), "</dt><dd>",
                   .html(cifras$cifra), "</dd></div>", collapse = ""),
    "</dl></div>"
  )
}

# Celda con el puntaje y una barra de 0 a 10. El largo sale del texto que se lee.
.html_barra <- function(texto) {
  largo <- suppressWarnings(as.numeric(texto)) * 10
  ifelse(is.na(largo), .html(texto), sprintf(
    "<span class=\"barra\"><i style=\"width:%.1f%%\"></i></span>%s", largo, texto
  ))
}

.html_tabla <- function(tabla, clase = "", alinear = NULL, titulo = NULL) {
  derecha <- if (is.null(alinear)) seq_along(tabla) > 1 else alinear == "r"
  marca <- ifelse(derecha, " class=\"num\"", "")
  filas <- vapply(seq_len(nrow(tabla)), function(i) {
    celdas <- vapply(tabla, function(x) as.character(x[[i]]), character(1))
    celdas[is.na(celdas)] <- "s. d."
    primera <- paste0("<th scope=\"row\">", celdas[1], "</th>")
    paste0("<tr>", primera, paste0("<td", marca[-1], ">", celdas[-1], "</td>",
                                   collapse = ""), "</tr>")
  }, character(1))
  # Como bloque literal: pandoc interpreta de otro modo las celdas con "s. d.".
  paste0(
    "\n```{=html}\n<div class=\"tabla\"><table class=\"", clase, "\">",
    if (!is.null(titulo)) paste0("<caption>", .html(titulo), "</caption>"),
    "<thead><tr>",
    paste0("<th scope=\"col\"", marca, ">", .html(names(tabla)), "</th>",
           collapse = ""),
    "</tr></thead><tbody>", paste(filas, collapse = ""),
    "</tbody></table></div>\n```\n"
  )
}

.html_pilares <- function(region, edicion) {
  tabla <- .resumen_pilares(region, edicion)
  tabla$Pilar <- .html(tabla$Pilar)
  tabla$Puntaje <- .html_barra(tabla$Puntaje)
  .html_tabla(tabla, "pilares")
}

.html_indicadores <- function(region, edicion, pilar) {
  tabla <- .detalle_indicadores(region, edicion, pilar)
  tabla$Indicador <- paste0(.html(tabla$Indicador), "<small>",
                            .html(tabla$Unidad), "</small>")
  tabla$Unidad <- NULL
  tabla$Valor <- .html(tabla$Valor)
  tabla$Puntaje <- .html_barra(tabla$Puntaje)
  .html_tabla(tabla, "indicadores")
}

.html_similares <- function(tabla) {
  tabla[-1] <- lapply(tabla[-1], function(x) sprintf("%.2f", x))
  tabla[[1]] <- .html(tabla[[1]])
  .html_tabla(tabla, "similares")
}

# Resumen escrito de una región, con las mismas oraciones que IncoreR Web.
.texto_resumen <- function(region, edicion) {
  pilares <- .datos_ficha(region, edicion)$pilares
  pilares <- pilares[match(.pilares, pilares$pilar_cod), ]
  unir <- function(puesto) {
    x <- .nombre_pilar(pilares$pilar_cod[pilares$puesto %in% puesto])
    if (length(x) < 2) return(x)
    ultimo <- x[length(x)]
    paste(paste(x[-length(x)], collapse = ", "),
          if (startsWith(ultimo, "I")) "e" else "y", ultimo)
  }
  mejor <- min(pilares$puesto, na.rm = TRUE)
  peor <- max(pilares$puesto, na.rm = TRUE)
  texto <- if (mejor == peor) {
    paste0("Ocupa el puesto ", mejor, " en todos los pilares.")
  } else {
    paste0("Su mejor puesto por pilar es el ", mejor, ", en ", unir(mejor),
           ", y el más bajo es el ", peor, ", en ", unir(peor), ".")
  }

  desde <- min(.ediciones_base())
  if (desde == edicion) return(texto)
  antes <- .pilares_coherentes(desde)
  ahora <- .pilares_coherentes(edicion)
  if (!region %in% rownames(antes$puntajes)) return(texto)
  aporte <- (ahora$puntajes[region, ] - antes$puntajes[region, ]) /
    length(.pilares)
  total <- sum(aporte)
  if (abs(total) < 0.005) {
    return(paste0(texto, " Su puntaje general es el mismo que en ", desde, "."))
  }
  mayor <- if (total > 0) which.max(aporte) else which.min(aporte)
  paste0(texto, " Desde ", desde, ", su puntaje general ",
         if (total > 0) "subió " else "bajó ", sprintf("%.2f", abs(total)),
         " puntos, y el pilar que más ",
         if (total > 0) "aportó al aumento" else "influyó en la baja", " fue ",
         .nombre_pilar(names(aporte)[mayor]), " (",
         sprintf("%+.2f", aporte[mayor]), "). El aporte es un cálculo propio.")
}
