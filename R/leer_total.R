#' Leer la base completa del INCORE
#'
#' Devuelve los puntajes de 0 a 10 y los valores originales de todos los
#' indicadores, con filtros opcionales. Para leer solo los puntajes se usa
#' [leer_incore()].
#'
#' La columna `edicion` es el año de publicación del índice. La columna `anio`
#' es el año del dato, que suele ser el anterior.
#'
#' @param ruta Dirección web, ruta de un archivo `.xlsx` o data frame. Por
#'   defecto es la base en uso, que se cambia con [incore_base()].
#' @param hoja Número o nombre de la hoja del Excel.
#' @param edicion Año o años de la edición.
#' @param anio Año o años del dato.
#' @param pilar Pilar o pilares, por código (`"EDU"`) o nombre.
#' @param indicador Indicador o indicadores, por código (`"EDU2"`), número
#'   (`"5.2"`) o nombre.
#' @param region Región o regiones, por código, nombre o grupo. Con `"ALL"` se
#'   incluyen todas.
#' @param unidad Unidad de medida. Con `"ALL"` se incluyen todas.
#' @param usar_codigos Si es `FALSE`, solo se aceptan nombres.
#' @param verbose Si es `TRUE`, informa los pasos de la lectura.
#' @return Un tibble con las columnas `edicion`, `pilar`, `indicador`, `unidad`,
#'   `fuente`, `nota`, `region`, `etiqueta`, `valor`, `posicion` y `anio`.
#' @family base
#' @examples
#' \dontrun{
#' leer_total(edicion = 2025, indicador = "EDU2", region = "gr_sur")
#' }
#' @export
leer_total <- function(ruta = incore_base(),
                       hoja = 1,
                       edicion = NULL,
                       anio = NULL,
                       pilar = NULL,
                       indicador = NULL,
                       region = NULL,
                       unidad = "ALL",
                       usar_codigos = TRUE,
                       verbose = TRUE) {
  df <- .filtrar_base(.leer_base(ruta, hoja, verbose), edicion, anio, pilar,
                      indicador, region, usar_codigos)
  if (!is.null(unidad) && !identical(unidad, "ALL")) {
    df <- df[df$unidad %in% sub("\\.$", "", unidad), ]
  }
  df <- dplyr::arrange(df[.columnas_base], .data$edicion, .data$anio,
                       .data$pilar, .data$indicador, .data$region)
  if (verbose) message("La consulta devuelve ", nrow(df), " filas.")
  df
}
