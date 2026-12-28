#' Unidad, fuente y nota de cada indicador
#'
#' Reúne lo que el IPE informa sobre cada indicador en la base: la unidad, la
#' fuente original, el año del dato y las notas sobre su medición. Conviene
#' revisarlo antes de comparar ediciones, porque algunos indicadores repiten el
#' dato de un año anterior o cambian de cobertura.
#'
#' La columna `repite_anterior` se calcula con la base. Es `TRUE` cuando todas
#' las regiones tienen el mismo valor que en la edición anterior. El puntaje
#' puede cambiar aunque el valor se repita, como ocurre en lectura de 2017 a 2018.
#'
#' Las notas se muestran como figuran en la base, sin la fecha de actualización.
#'
#' @param indicador Indicador o indicadores, por código, número o nombre. Con
#'   `NULL` se incluyen todos.
#' @param ediciones Una o más ediciones. Con `NULL` se usa la más reciente.
#' @return Un tibble con las columnas `edicion`, `codigo`, `indicador`, `unidad`,
#'   `fuente`, `anio`, `repite_anterior` y `nota`.
#' @seealso [escala_indicadores()] y [verificar_base()].
#' @family base
#' @examples
#' \dontrun{
#' fuentes_indicadores("SAL2")
#'
#' # Ediciones que repiten el dato de lectura
#' fuentes_indicadores("EDU2", ediciones = 2016:2025)
#' }
#' @export
fuentes_indicadores <- function(indicador = NULL, ediciones = NULL) {
  todas <- .ediciones_base()
  ediciones <- if (is.null(ediciones)) max(todas) else
    .validar_ediciones(ediciones, todas)
  codigos <- setdiff(catalogo_indicadores()$codigo, "GEN")
  if (!is.null(indicador)) codigos <- setdiff(.codigo_indicador(indicador), "GEN")
  if (!length(codigos)) {
    stop("El puntaje general no tiene una fuente propia. Elige un indicador.",
         call. = FALSE)
  }

  df <- .leer_base()
  df <- df[!df$unidad %in% .puntaje & df$ind_cod %in% codigos &
             df$region != "Perú", ]
  repite <- function(codigo, edicion) {
    antes <- todas[match(edicion, todas) - 1L]
    if (!length(antes) || is.na(antes)) return(NA)
    valor <- function(e) {
      x <- df[df$ind_cod == codigo & df$edicion == e, ]
      x$valor[match(sort(unique(df$region)), x$region)]
    }
    ahora <- valor(edicion)
    previo <- valor(antes)
    ambos <- !is.na(ahora) & !is.na(previo)
    if (!any(ambos)) return(NA)
    all(abs(ahora[ambos] - previo[ambos]) < 1e-9)
  }

  filas <- expand.grid(codigo = codigos, edicion = ediciones,
                       stringsAsFactors = FALSE)
  propia <- df[match(paste(filas$codigo, filas$edicion),
                     paste(df$ind_cod, df$edicion)), ]
  tibble::tibble(
    edicion = filas$edicion,
    codigo = filas$codigo,
    indicador = .nombre_indicador(filas$codigo),
    unidad = propia$unidad,
    fuente = propia$fuente,
    anio = propia$anio,
    repite_anterior = unlist(Map(repite, filas$codigo, filas$edicion),
                             use.names = FALSE),
    nota = .limpiar_nota(propia$nota)
  )
}

# La fecha de actualización avanza un año en cada fila del Excel (2025, 2026,
# hasta 2050) por un relleno automático. No es un dato y se omite.
.limpiar_nota <- function(x) {
  trimws(sub("\\s*Actualización \\d{2}/\\d{2}/\\d{4}\\.?$", "", x))
}
