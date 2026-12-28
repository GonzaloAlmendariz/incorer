#' Leer los puntajes del INCORE
#'
#' Devuelve solo los puntajes de 0 a 10. Los valores en su unidad original se
#' leen con [leer_total()].
#'
#' @inheritParams leer_total
#' @param agregar_codigos Si es `TRUE`, agrega las columnas `pilar_cod` e
#'   `ind_cod`.
#' @return Un tibble con las mismas columnas que [leer_total()].
#' @family base
#' @examples
#' \dontrun{
#' leer_incore(edicion = 2025, pilar = "SAL")
#' }
#' @export
leer_incore <- function(ruta = incore_base(),
                        hoja = 1,
                        edicion = NULL,
                        anio = NULL,
                        pilar = NULL,
                        indicador = NULL,
                        region = NULL,
                        usar_codigos = TRUE,
                        agregar_codigos = FALSE,
                        verbose = TRUE) {
  df <- .filtrar_base(.leer_base(ruta, hoja, verbose), edicion, anio, pilar,
                      indicador, region, usar_codigos)
  df <- df[df$unidad %in% .puntaje, ]
  columnas <- c(.columnas_base, if (agregar_codigos) c("pilar_cod", "ind_cod"))
  if (verbose) message("La consulta devuelve ", nrow(df), " filas de puntajes.")
  df[columnas]
}
