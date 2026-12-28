#' Cita de los datos del INCORE
#'
#' Devuelve la referencia de la edición usada, para la bibliografía o la nota de
#' una tabla o un gráfico. Los resultados de todas las ediciones se toman de una misma
#' base, así que corresponde citar la más reciente, que es la opción por defecto. Los del
#' informe de un año anterior pueden diferir, como se explica en [incore_base()]. La cita del paquete se obtiene con
#' `citation("incorer")`.
#'
#' Según los términos de su sitio web, el IPE admite el uso con fines informativos
#' y educativos, y prohíbe la reproducción, modificación o distribución con fines
#' comerciales sin su autorización.
#'
#' @param edicion Edición del índice. Con `NULL` se usa la más reciente de la
#'   base. No necesita descargarla.
#' @param formato `"texto"` devuelve la referencia en estilo APA, `"nota"`, una
#'   línea para el pie de un gráfico y `"bibtex"`, una entrada para un archivo
#'   `.bib`.
#' @return Un texto.
#' @references Términos y política de privacidad de INCORE Perú:
#'   <https://incoreperu.pe/terminos-y-politica-de-privacidad>
#' @family base
#' @examples
#' citar_incore(2025)
#' citar_incore(2025, formato = "nota")
#' cat(citar_incore(2025, formato = "bibtex"))
#' @export
citar_incore <- function(edicion = NULL,
                         formato = c("texto", "nota", "bibtex")) {
  formato <- match.arg(formato)
  if (is.null(edicion)) edicion <- max(as.integer(catalogo_anio()$codigo))
  edicion <- suppressWarnings(as.integer(as.character(edicion)))
  if (length(edicion) != 1L || is.na(edicion)) {
    stop("`edicion` debe ser un año, por ejemplo 2025.", call. = FALSE)
  }
  switch(
    formato,
    texto = paste0("Instituto Peruano de Economía. (", edicion, "). Índice de ",
                   "Competitividad Regional (INCORE) ", edicion,
                   " [Base de datos]. https://incoreperu.pe"),
    nota = paste0("Fuente: INCORE ", edicion,
                  ", Instituto Peruano de Economía (IPE)."),
    bibtex = paste0(
      "@misc{incore", edicion, ",\n",
      "  author = {{Instituto Peruano de Economía}},\n",
      "  title = {Índice de Competitividad Regional (INCORE) ", edicion, "},\n",
      "  year = {", edicion, "},\n",
      "  note = {Base de datos},\n",
      "  url = {https://incoreperu.pe}\n}\n"
    )
  )
}
