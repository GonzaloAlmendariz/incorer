# Consultas sobre el índice: búsqueda, escala de puntajes, simulación, regiones
# similares y verificación de la base.

#' Buscar indicadores por palabra
#'
#' Busca en los nombres de los indicadores y de los pilares, sin distinguir
#' mayúsculas ni tildes.
#'
#' @param texto Una o más palabras. Se devuelven los indicadores que contienen
#'   todas las palabras de al menos un elemento.
#' @return Un tibble con `codigo`, `indicador` y `pilar`.
#' @examples
#' buscar_indicador("agua")
#' buscar_indicador(c("brecha", "embarazo"))
#' @export
buscar_indicador <- function(texto) {
  if (!is.character(texto) || !any(nzchar(trimws(texto)))) {
    stop("`texto` debe ser una palabra, por ejemplo \"agua\".", call. = FALSE)
  }
  dic <- catalogo_indicadores()
  dic <- dic[dic$codigo != "GEN", ]
  donde <- .simplificar(paste(dic$codigo, dic$etiqueta, dic$pilar_nom))
  coincide <- lapply(strsplit(.simplificar(texto[nzchar(texto)]), " "),
                     function(palabras) {
    Reduce(`&`, lapply(palabras, grepl, x = donde, fixed = TRUE))
  })
  dic <- dic[Reduce(`|`, coincide), ]
  if (!nrow(dic)) message("Ningún indicador contiene ese texto.")
  tibble::tibble(codigo = dic$codigo, indicador = dic$etiqueta,
                 pilar = dic$pilar_nom)
}
