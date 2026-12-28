#' Tabla del puntaje general por edición
#'
#' @inheritParams parametros
#' @param pilar Pilar, por código o nombre. Con `NULL` se usa el índice general.
#' @return Un tibble con una columna `puntaje_AAAA` por edición. Con `largo = TRUE`, una
#'   fila por región y edición, que es la forma que usa ggplot2. Con `gt = TRUE`, una
#'   tabla gt.
#' @family general
#' @examples
#' \dontrun{
#' general_tabla(2023:2025, regiones = "gr_norte")
#' general_tabla(2020:2025, gt = TRUE)
#' general_tabla(2020:2025, regiones = "gr_norte", largo = TRUE)
#' }
#' @export
general_tabla <- function(ediciones = NULL,
                          regiones = "ALL",
                          usar_codigos = TRUE,
                          incluir_peru = FALSE,
                          gt = FALSE,
                          pilar = NULL,
                          largo = FALSE) {

  # ---- Validaciones ----
  ediciones <- .varias_ediciones(ediciones)
  pilar     <- .pilar_o_general(pilar, usar_codigos)

  # ---- Datos ----
  df <- .datos(
    tipo         = "puntaje",
    ediciones    = ediciones,
    pilar        = pilar,
    indicador    = "GEN",
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru
  ) |>
    dplyr::mutate(valor = round(.data$valor, 2))

  # ---- Formato largo: una fila por región y edición ----
  if (isTRUE(largo) && !isTRUE(gt)) {
    return(
      df |>
        dplyr::arrange(.simplificar(.data$region), .data$edicion) |>
        dplyr::select("region", "edicion", "valor")
    )
  }

  # ---- Formato ancho: una fila por región y una columna por edición ----
  columnas <- paste0("puntaje_", ediciones)
  tabla <- df |>
    dplyr::mutate(columna = factor(paste0("puntaje_", .data$edicion), levels = columnas)) |>
    .a_lo_ancho()
  if (!isTRUE(gt)) return(tabla)

  # ---- Formato gt ----
  .requiere("gt", "dar formato a las tablas")
  columnas <- setdiff(names(tabla), "region")
  medida   <- if (pilar == "GEN") "Puntaje general" else "Puntaje del pilar"
  .formato_gt(
    tabla,
    titulo    = .nombre_pilar(pilar),
    subtitulo = paste0(medida, " (0 a 10), ", .con_edicion(ediciones)),
    nota      = .fuente_ipe()
  ) |>
    gt::fmt_number(columns = dplyr::all_of(columnas), decimals = 2) |>
    gt::cols_label(.list = stats::setNames(
      as.list(sub("puntaje_", "", columnas)), columnas
    ))
}
