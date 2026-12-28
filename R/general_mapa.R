#' Mapa del puntaje general
#'
#' @inheritParams parametros
#' @param pilar Pilar, por código o nombre. Con `NULL` se usa el índice general.
#' @param mapa_sf Mapa propio, en formato `sf` y con la columna `region`. Por
#'   defecto se usa [peru_mapa].
#' @param paleta Paleta de colores continua.
#' @param simplificar Tolerancia para simplificar los límites, en grados. Con 0
#'   no se simplifican.
#' @param zoom Si es `TRUE`, acerca el mapa a las regiones seleccionadas.
#' @param expand_zoom Margen alrededor de las regiones, como proporción.
#' @param etiquetas Rótulos: `"region"` muestra el nombre y el dato, `"repel"`
#'   solo el dato sin superposiciones, `"texto"` el dato dentro de cada región y
#'   `"ninguna"` los omite.
#' @return Un gráfico de ggplot2.
#' @family general
#' @examples
#' \dontrun{
#' general_mapa(2025)
#' general_mapa(2025, regiones = "gr_sur", zoom = TRUE, etiquetas = "region")
#' }
#' @export
general_mapa <- function(edicion = NULL,
                         pilar = NULL,
                         regiones = "ALL",
                         usar_codigos = TRUE,
                         mapa_sf = NULL,
                         paleta = c("incorer", "blues", "greens", "viridis",
                                    "cividis", "magma", "divergente"),
                         simplificar = 0,
                         zoom = FALSE,
                         expand_zoom = 0.04,
                         etiquetas = c("region", "repel", "texto", "ninguna"),
                         resaltar = NULL) {

  # ---- Validaciones ----
  edicion   <- .una_edicion(edicion)
  pilar     <- .pilar_o_general(pilar, usar_codigos)
  paleta    <- .elegir(paleta, .paletas_continuas)
  etiquetas <- .elegir(etiquetas, .etiquetas_mapa)

  # ---- Datos ----
  df <- .datos(
    tipo         = "puntaje",
    ediciones    = edicion,
    pilar        = pilar,
    indicador    = "GEN",
    regiones     = regiones,
    usar_codigos = usar_codigos
  )

  # ---- Gráfico ----
  textos <- .titulo_general(pilar, edicion)
  .g_mapa(
    df,
    titulo        = textos$titulo,
    subtitulo     = textos$subtitulo,
    nota          = .fuente_ipe(),
    paleta        = paleta,
    limites       = c(0, 10),
    titulo_escala = .eje_puntaje,
    unidad        = .puntaje,
    mapa_sf       = mapa_sf,
    simplificar   = simplificar,
    zoom          = zoom,
    expand_zoom   = expand_zoom,
    etiquetas     = etiquetas,
    resaltar      = resaltar,
    usar_codigos  = usar_codigos
  )
}
