#' Tabla del puntaje general por edición
#'
#' @inheritParams parametros
#' @return Un tibble con una columna `puntaje_AAAA` por edición, o una tabla gt.
#' @examples
#' \dontrun{
#' general_tabla(2023:2025, regiones = "gr_norte")
#' general_tabla(2020:2025, gt = TRUE)
#' }
#' @export
general_tabla <- function(ediciones = NULL,
                          regiones = "ALL",
                          usar_codigos = TRUE,
                          incluir_peru = FALSE,
                          gt = FALSE) {
  ediciones <- .varias_ediciones(ediciones)
  df <- .datos("puntaje", ediciones, "GEN", "GEN", regiones, usar_codigos,
               incluir_peru)
  df$valor <- round(df$valor, 2)
  df$columna <- factor(paste0("puntaje_", df$edicion),
                       paste0("puntaje_", ediciones))
  tabla <- .a_lo_ancho(df)
  if (!isTRUE(gt)) return(tabla)

  .requiere("gt", "dar formato a las tablas")
  columnas <- setdiff(names(tabla), "region")
  .formato_gt(tabla, "Índice de Competitividad Regional",
              paste0("Puntaje general (0 a 10), ", .con_edicion(ediciones)),
              .fuente_ipe()) |>
    gt::fmt_number(columns = dplyr::all_of(columnas), decimals = 2) |>
    gt::cols_label(.list = stats::setNames(
      as.list(sub("puntaje_", "", columnas)), columnas
    ))
}
