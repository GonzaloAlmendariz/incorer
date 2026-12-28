#' Tabla del puntaje general o de los pilares
#'
#' Con `modo = "general"` equivale a [general_tabla()]. Con `modo = "pilares"`
#' muestra los seis pilares de una edición.
#'
#' @inheritParams parametros
#' @param modo `"general"` o `"pilares"`. El modo `"pilares"` admite una sola
#'   edición.
#' @param largo Con `modo = "pilares"`, si es `TRUE` devuelve una fila por
#'   región y pilar.
#' @return Un tibble o una tabla gt.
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
  if (modo == "general") {
    return(general_tabla(ediciones, regiones, usar_codigos, incluir_peru, gt))
  }
  edicion <- .validar_ediciones(ediciones, .ediciones_base(), "ediciones",
                                maximo = 1L)
  df <- .datos("puntaje", edicion, .pilares, "GEN", regiones, usar_codigos,
               incluir_peru, verbose)
  df$valor <- round(df$valor, 2)
  df$columna <- factor(.nombre_pilar(df$pilar_cod), .nombre_pilar(.pilares))
  if (isTRUE(largo) && !isTRUE(gt)) {
    df <- df[order(.simplificar(df$region), df$columna), ]
    return(tibble::tibble(region = df$region, pilar = df$columna,
                          valor = df$valor))
  }
  tabla <- .a_lo_ancho(df)
  if (!isTRUE(gt)) return(tabla)

  .requiere("gt", "dar formato a las tablas")
  .formato_gt(tabla, "Índice de Competitividad Regional",
              paste0("Puntaje por pilar (0 a 10), INCORE ", edicion),
              .fuente_ipe()) |>
    gt::fmt_number(columns = -"region", decimals = 2)
}
