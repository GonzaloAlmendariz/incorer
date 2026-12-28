#' Regiones con un perfil similar
#'
#' Ordena las regiones por su cercanía a la elegida en los puntajes de los seis
#' pilares. La distancia es la raíz del promedio de las diferencias al cuadrado,
#' en puntos de la escala de 0 a 10. Una distancia de 1 equivale a una diferencia
#' típica de un punto por pilar.
#'
#' @inheritParams parametros
#' @param region Una región, por código o nombre.
#' @param n Número de regiones que se devuelven.
#' @return Un tibble con la distancia y el puntaje de cada pilar. La primera fila
#'   es la región elegida.
#' @family region
#' @examples
#' \dontrun{
#' regiones_similares("Cusco", 2025)
#' }
#' @export
regiones_similares <- function(region,
                               edicion = NULL,
                               n = 5,
                               usar_codigos = TRUE) {
  edicion <- .una_edicion(edicion)
  region <- .una_region(region, usar_codigos)
  df <- .datos("puntaje", edicion, .pilares, "GEN")
  df$columna <- factor(df$pilar_cod, .pilares)
  ancha <- .a_lo_ancho(df)
  puntajes <- as.matrix(ancha[.pilares])
  propio <- puntajes[ancha$region == region, ]
  distancia <- sqrt(rowMeans(sweep(puntajes, 2, propio)^2))
  salida <- tibble::tibble(region = ancha$region,
                           distancia = round(distancia, 2),
                           round(ancha[.pilares], 2))
  utils::head(salida[order(distancia), ], n + 1)
}
