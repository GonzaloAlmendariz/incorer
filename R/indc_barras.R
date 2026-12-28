#' Ranking de regiones por indicador
#'
#' `indc_barras()` usa el puntaje de 0 a 10 y `valor_barras()`, el valor en su
#' unidad original.
#'
#' En el puntaje, un número mayor siempre es un mejor resultado. En el valor
#' original depende del indicador: en anemia infantil, por ejemplo, un
#' porcentaje mayor es un peor resultado.
#'
#' @inheritParams parametros
#' @param pilar Opcional. Si se indica, se comprueba que el indicador pertenece
#'   a ese pilar. También admite el indicador, si `indicador` se omite.
#' @return Un gráfico de ggplot2.
#' @family indicador
#' @examples
#' \dontrun{
#' indc_barras(2025, indicador = "EDU2", resaltar = "Cusco")
#' valor_barras(2025, "EDU2", incluir_peru = TRUE)
#' }
#' @export
indc_barras <- function(edicion = NULL,
                        pilar = NULL,
                        indicador = NULL,
                        regiones = "ALL",
                        usar_codigos = TRUE,
                        incluir_peru = FALSE,
                        paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                        mostrar_leyenda = FALSE,
                        resaltar = NULL,
                        label_indicador = c("nombre", "codigo")) {
  .barras_indicador(
    tipo            = "puntaje",
    edicion         = .una_edicion(edicion),
    pilar           = pilar,
    indicador       = indicador,
    regiones        = regiones,
    usar_codigos    = usar_codigos,
    incluir_peru    = incluir_peru,
    paleta          = paleta,
    leyenda         = mostrar_leyenda,
    resaltar        = resaltar,
    label_indicador = .elegir_label(label_indicador)
  )
}
