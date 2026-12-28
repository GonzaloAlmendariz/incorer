# Compila una plantilla de inst/informe en HTML o en Word. La comparten
# informe_region() e informe_edicion().
.compilar_informe <- function(plantilla, archivo, titulo, subtitulo, pagina,
                              params, abrir) {

  # ---- Archivo ----
  extension <- tolower(tools::file_ext(archivo))
  if (!extension %in% c("html", "docx")) {
    stop("`archivo` debe terminar en .html o .docx.", call. = FALSE)
  }
  carpeta <- normalizePath(dirname(archivo), mustWork = FALSE)
  if (!dir.exists(carpeta)) {
    stop("No existe la carpeta '", dirname(archivo), "'.", call. = FALSE)
  }

  # ---- Dentro de otro documento, que knitr no permite compilar en la misma sesión ----
  if (isTRUE(getOption("knitr.in.progress"))) {
    return(.compilar_en_otra_sesion(plantilla = plantilla,
                                    archivo   = file.path(carpeta, basename(archivo)),
                                    titulo    = titulo,
                                    subtitulo = subtitulo,
                                    pagina    = pagina,
                                    params    = params,
                                    abrir     = FALSE))
  }

  # ---- Taller: carpeta temporal, porque la del paquete es de solo lectura ----
  taller <- tempfile("incorer")
  dir.create(taller)
  on.exit(unlink(taller, recursive = TRUE), add = TRUE)
  carpetas <- system.file(c("informe", "explorador/fuentes"),
                          package = "incorer")
  file.copy(list.files(carpetas, full.names = TRUE), taller)

  # ---- Formato ----
  datos <- function(...) {
    c(rbind("--metadata", paste0(names(c(...)), "=", c(...))))
  }
  formato <- if (extension == "html") {
    # El título va en la cabecera del documento, no en la que agrega pandoc.
    rmarkdown::html_document(theme = NULL, css = "informe.css",
                             self_contained = TRUE, mathjax = NULL,
                             highlight = NULL,
                             pandoc_args = datos(pagetitle = pagina))
  } else {
    rmarkdown::word_document(
      reference_docx = "referencia.docx",
      pandoc_args = datos(title = titulo, subtitle = subtitulo)
    )
  }

  # ---- Letras: las del paquete si se pueden dibujar, sin cambiar la sesión ----
  previas <- options("incorer.letra", "incorer.letra_titulo",
                     "incorer.tamano_fijo")
  on.exit(options(previas), add = TRUE)
  options(incorer.tamano_fijo = TRUE)
  con_letras <- requireNamespace("ragg", quietly = TRUE) &&
    requireNamespace("systemfonts", quietly = TRUE)
  letras_incore(con_letras)

  # ---- Documento ----
  salida <- file.path(carpeta, basename(archivo))
  rmarkdown::render(
    file.path(taller, plantilla), output_format = formato, output_file = salida,
    params = c(params, dispositivo = if (con_letras) "ragg_png" else "png"),
    # Las rutas relativas se leen desde la carpeta de trabajo y no desde la temporal.
    knit_root_dir = getwd(),
    envir = new.env(parent = asNamespace("incorer")), quiet = TRUE
  )
  if (isTRUE(abrir)) utils::browseURL(salida)
  invisible(salida)
}

# Compila el informe en una sesión nueva de R, con la misma base y los mismos grupos de
# regiones. Así se pueden generar varios informes desde un documento de Quarto o R Markdown.
.compilar_en_otra_sesion <- function(...) {
  bibliotecas <- Sys.getenv("R_LIBS", unset = NA)
  on.exit(if (is.na(bibliotecas)) Sys.unsetenv("R_LIBS") else Sys.setenv(R_LIBS = bibliotecas))
  Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))

  opciones <- options()
  opciones <- opciones[startsWith(names(opciones), "incorer.")]
  compilar <- function(estado, opciones, argumentos) {
    options(opciones)
    list2env(estado, envir = .incorer)
    do.call(.compilar_informe, argumentos)
  }
  environment(compilar) <- asNamespace("incorer")
  salida <- xfun::Rscript_call(
    fun  = compilar,
    args = list(estado = as.list(.incorer), opciones = opciones, argumentos = list(...)),
    fail = "No se pudo generar el informe"
  )
  invisible(salida)
}

# Tabla en Word. La página web tiene las suyas, con barras.
.tabla_word <- function(x, align, ..., anchos = NULL) {
  align <- strsplit(paste(align, collapse = ""), "")[[1]]
  x[] <- lapply(x, function(v) ifelse(is.na(v), "s. d.", as.character(v)))
  lineas <- knitr::kable(x, format = "pipe", row.names = FALSE, align = align, ...)
  # El número de guiones define el ancho relativo de cada columna.
  if (!is.null(anchos)) {
    lineas[2] <- paste0("|", paste0(strrep("-", anchos), ifelse(align == "r", ":", ""),
                                    collapse = "|"), "|")
  }
  cat(lineas, "", sep = "\n")
  # En la plantilla, cada fila va en la misma página que la siguiente. El párrafo
  # separador termina esa unión y evita que la tabla arrastre lo que viene después.
  cat("\n::: {custom-style=\"Separador\"}\n&nbsp;\n:::\n\n")
}
