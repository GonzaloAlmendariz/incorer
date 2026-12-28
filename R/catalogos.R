#' Catálogos de ediciones, pilares, indicadores y regiones
#'
#' Tablas de referencia con los códigos que aceptan las funciones del paquete.
#' No necesitan descargar la base, salvo `catalogo_anio()`, que lee las
#' ediciones disponibles en la base en uso si ya está cargada.
#'
#' `catalogo_indicador()` conserva el nombre exacto que figura en la base del
#' IPE. Si la base en uso ya se leyó, se toma el nombre de su edición más
#' reciente. `catalogo_indicadores()` agrega el pilar, el número y una etiqueta sin
#' numeración, que es la que usan los gráficos.
#'
#' @return Un tibble. Todos los catálogos tienen las columnas `codigo` y
#'   `nombre`. `catalogo_indicadores()` agrega `pilar_cod`, `pilar_nom`,
#'   `numero` y `etiqueta`.
#' @family base
#' @examples
#' catalogo_pilar()
#' catalogo_indicadores()
#' @name catalogos
NULL

#' @rdname catalogos
#' @export
catalogo_anio <- function() {
  .cargar_base_propia()
  ediciones <- if (is.null(.incorer$tabla)) 2016:2025 else .ediciones_base()
  tibble::tibble(codigo = as.character(ediciones),
                 nombre = as.character(ediciones))
}

#' @rdname catalogos
#' @export
catalogo_pilar <- function() {
  tibble::tibble(
    codigo = c("GEN", "ECO", "LAB", "INF", "SAL", "EDU", "INS"),
    nombre = c("Índice de Competitividad Regional", "Entorno económico",
               "Laboral", "Infraestructura", "Salud", "Educación",
               "Instituciones")
  )
}

#' @rdname catalogos
#' @export
catalogo_indicador <- function() {
  df <- .catalogo_2025()
  .cargar_base_propia()
  propios <- .incorer$indicadores
  if (is.null(propios)) return(df)
  i <- match(df$codigo, propios$codigo)
  df$nombre <- dplyr::coalesce(propios$nombre[i], df$nombre)
  # Los indicadores nuevos van al final de su pilar.
  nuevos <- propios[!propios$codigo %in% df$codigo, c("codigo", "nombre")]
  df <- rbind(df, nuevos)
  pilar <- match(substr(df$codigo, 1, 3), catalogo_pilar()$codigo)
  df[order(pilar, suppressWarnings(as.integer(substring(df$codigo, 4)))), ]
}

.catalogo_2025 <- function() {
  tibble::tibble(
    codigo = c(
      "GEN","ECO1","ECO2","ECO3","ECO4","ECO5","ECO6","ECO7",
      "LAB1","LAB2","LAB3","LAB4","LAB5","LAB6","LAB7",
      "INF1","INF2","INF3","INF4","INF5","INF6","INF7",
      "SAL1","SAL2","SAL3","SAL4","SAL5","SAL6","SAL7",
      "EDU1","EDU2","EDU3","EDU4","EDU5","EDU6","EDU7",
      "INS1","INS2","INS3","INS4","INS5","INS6","INS7"
    ),
    nombre = c(
      "General",
      "1.1 PBI real en logaritmos",
      "1.2 Trabajadores en grandes empresas (más de 100 trabajadores)",
      "1.3 Gasto real pre cápita mensual",
      "1.4 Apertura externa",
      "1.5 Tenencia de cuentas",
      "1.6 Acceso al crédito",
      "1.7 Billeteras digitales",
      "2.1 Ingreso por hora por trabajo",
      "2.2 Formalidad laboral",
      "2.3 Trabajadores que ganan menos que el salario mínimo",
      "2.4 Jóvenes que no estudian ni trabajan",
      "2.5 Fuerza laboral educada",
      "2.6 Brecha de género en participación laboral",
      "2.7 Brecha de género en ingresos laborales",
      "3.1 Hogares con acceso a agua",
      "3.2 Hogares con acceso a saneamiento",
      "3.3 Continuidad en la provisión de agua",
      "3.4 Acceso a agua clorada",
      "3.5 Precio medio de electricidad",
      "3.6 Densidad del transporte aéreo nacional",
      "3.7 Uso de internet",
      "4.1 Desnutrición crónica",
      "4.2 Anemia infantil",
      "4.3 Vacunación",
      "4.4 Embarazo adolescente",
      "4.5 Cobertura del personal médico público",
      "4.6 Desabastecimiento de medicamentos",
      "4.7 Camas hospitalarias",
      "5.1 Conclusión secundaria",
      "5.2 Logro educativo en primaria en lectura",
      "5.3 Logro educativo en primaria en matemáticas",
      "5.4 Colegios con acceso a internet",
      "5.5 Locales escolares con acceso a electricidad",
      "5.6 Locales escolares con acceso a agua",
      "5.7 Locales escolares con acceso a desagüe",
      "6.1 Percepción de la gestión pública regional",
      "6.2 Recaudación municipal por habitante",
      "6.3 Atomización de proyectos",
      "6.4 Resolución de expedientes judiciales",
      "6.5 Conflictividad social",
      "6.6 Victimización por hechos delictivos",
      "6.7 Comisarías en buen estado"
    )
  )
}

#' @rdname catalogos
#' @export
catalogo_indicadores <- function() {
  df <- catalogo_indicador()
  pilares <- catalogo_pilar()
  df$pilar_cod <- substr(df$codigo, 1, 3)
  df$pilar_nom <- pilares$nombre[match(df$pilar_cod, pilares$codigo)]
  df$numero <- stringr::str_match(df$nombre, "^(\\d+\\.\\d+)")[, 2]
  df$etiqueta <- .etiqueta_indicador(df$nombre)
  df
}

#' @rdname catalogos
#' @export
catalogo_region <- function() {
  tibble::tibble(
    codigo = c("AMZ", "ANC", "APC", "AQP", "AYA", "CJM", "CUS", "HVC", "HCO",
               "ICA", "JUN", "LAL", "LAM", "LIM*", "LIMPR", "LOR", "MDD", "MOQ",
               "PAS", "PIU", "PUN", "SNM", "TAC", "TUM", "UCY", "PER"),
    nombre = c("Amazonas", "Áncash", "Apurímac", "Arequipa", "Ayacucho",
               "Cajamarca", "Cusco", "Huancavelica", "Huánuco", "Ica", "Junín",
               "La Libertad", "Lambayeque", "Lima*", "Lima Provincias",
               "Loreto", "Madre de Dios", "Moquegua", "Pasco", "Piura", "Puno",
               "San Martín", "Tacna", "Tumbes", "Ucayali", "Perú")
  )
}
