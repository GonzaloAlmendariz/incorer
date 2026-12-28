#' Tabla del puntaje general o de los pilares
#'
#' Con `modo = "general"` equivale a [general_tabla()]. Con `modo = "pilares"`
#' muestra los seis pilares de una edición.
#'
#' @inheritParams parametros
#' @param modo `"general"` o `"pilares"`. El modo `"pilares"` admite una sola
#'   edición.
#' @param largo Si es `TRUE`, devuelve una fila por región y edición o, con
#'   `modo = "pilares"`, una por región y pilar.
#' @return Un tibble o una tabla gt.
#' @family indicador
#' @examples
#' \dontrun{
#' ind_tabla(2025, modo = "pilares", gt = TRUE)
#' }
#' @export
ind_tabla <- function(ediciones = NULL,
                      regiones = "ALL",
                      modo = c("general", "pilares"),
                      largo = FALSE,
                      usar_codigos = TRUE,
                      gt = FALSE,
                      verbose = FALSE,
                      incluir_peru = FALSE) {
  modo <- .elegir(modo, c("general", "pilares"))

  # ---- Modo general: una columna por edición ----
  if (modo == "general") {
    return(general_tabla(
      ediciones    = ediciones,
      regiones     = regiones,
      usar_codigos = usar_codigos,
      incluir_peru = incluir_peru,
      gt           = gt,
      largo        = largo
    ))
  }

  # ---- Modo pilares: una edición y una columna por pilar ----
  edicion <- .una_edicion(ediciones)
  df <- .datos(
    tipo         = "puntaje",
    ediciones    = edicion,
    pilar        = .pilares,
    indicador    = "GEN",
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru,
    verbose      = verbose
  ) |>
    dplyr::mutate(
      valor   = round(.data$valor, 2),
      columna = factor(.nombre_pilar(.data$pilar_cod), .nombre_pilar(.pilares))
    )
  if (isTRUE(largo) && !isTRUE(gt)) {
    return(
      df |>
        dplyr::arrange(.simplificar(.data$region), .data$columna) |>
        dplyr::select("region", pilar = "columna", "valor")
    )
  }
  tabla <- .a_lo_ancho(df)
  if (!isTRUE(gt)) return(tabla)

  # ---- Formato gt ----
  .requiere("gt", "dar formato a las tablas")
  .formato_gt(
    tabla,
    titulo    = .nombre_pilar("GEN"),
    subtitulo = paste0("Puntaje por pilar (0 a 10), INCORE ", edicion),
    nota      = .fuente_ipe()
  ) |>
    gt::fmt_number(columns = -"region", decimals = 2)
}
