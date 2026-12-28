#' @rdname rango_puestos
#' @export
general_ponderacion <- function(edicion = NULL,
                                variacion = 0.5,
                                resaltar = NULL,
                                usar_codigos = TRUE) {
  edicion <- .una_edicion(edicion)
  df <- rango_puestos(edicion, variacion)
  peso <- function(x) format(round(x, 2), nsmall = 0, trim = TRUE)
  .g_rangos(
    df, .resaltadas(resaltar, df$region, usar_codigos),
    titulo = "Puesto según el peso de los pilares",
    subtitulo = paste0(
      "Punto: puesto publicado, INCORE ", edicion,
      ". Franja: puestos que alcanza si cada pilar pesa ", peso(1 - variacion),
      ", 1 o ", peso(1 + variacion)
    )
  )
}
