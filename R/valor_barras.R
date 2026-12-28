#' @rdname indc_barras
#' @param label_indicador `"nombre"` o `"cod"`. Determina si el título usa el
#'   nombre o el código del indicador.
#' @export
valor_barras <- function(edicion = NULL,
                         pilar = NULL,
                         indicador = NULL,
                         regiones = "ALL",
                         usar_codigos = TRUE,
                         incluir_peru = FALSE,
                         paleta = c("incorer", "ipe", "okabe_ito", "viridis"),
                         mostrar_leyenda = FALSE,
                         label_indicador = c("nombre", "cod"),
                         resaltar = NULL) {
  edicion <- .una_edicion(edicion)
  paleta <- .elegir(paleta, .paletas_discretas)
  label_indicador <- .elegir(label_indicador, c("nombre", "cod"))
  ind <- .resolver_indicador(indicador, pilar, usar_codigos)
  df <- .datos("valor", edicion, NULL, ind, regiones, usar_codigos,
               incluir_peru)
  df$texto <- .formato_valor(df$valor, .unidad_de(df))
  .g_barras(df, if (label_indicador == "cod") ind else .nombre_indicador(ind),
            .subtitulo_valor(df, edicion), .nota_fuente(df), paleta,
            mostrar_leyenda, resaltar, usar_codigos)
}
