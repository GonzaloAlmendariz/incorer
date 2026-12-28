#' @rdname comparar_metodos
#' @export
general_metodos <- function(edicion = NULL,
                            resaltar = NULL,
                            usar_codigos = TRUE) {
  edicion <- .una_edicion(edicion)
  df <- comparar_metodos(edicion)
  .g_rangos(
    df, .resaltadas(resaltar, df$region, usar_codigos),
    titulo = "Puesto según el método de cálculo",
    subtitulo = paste0(
      "Punto: puesto publicado, INCORE ", edicion, ". Franja: puestos que alcanza ",
      "con otras escalas, con la media geométrica o sin un indicador"
    )
  )
}
