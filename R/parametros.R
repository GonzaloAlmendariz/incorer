#' Argumentos comunes de los gráficos y tablas
#'
#' @param edicion Edición del INCORE, por ejemplo `2025`. Si se omite, se usa la
#'   más reciente de la base.
#' @param ediciones Ediciones del INCORE, por ejemplo `2020:2025`. Si se omiten,
#'   se usan todas las de la base.
#' @param pilar Pilar, por código (`"EDU"`) o nombre (`"Educación"`). Los
#'   códigos están en [catalogo_pilar()].
#' @param indicador Indicador, por código (`"EDU2"`), número (`"5.2"`) o nombre.
#'   Los códigos están en [catalogo_indicadores()].
#' @param indicadores `"ALL"` para todos los indicadores del pilar, o un vector
#'   de códigos, números o nombres.
#' @param regiones `"ALL"` para las 25 regiones, o un vector de códigos,
#'   nombres y grupos. Un guion delante excluye: `c("gr_costa", "-Lima*")`. Ver
#'   [resolver_regiones_grupos()].
#' @param usar_codigos Si es `FALSE`, solo se aceptan nombres.
#' @param incluir_peru Si es `TRUE`, agrega el dato nacional que publica el IPE.
#' @param paleta Paleta de colores. Con `"incorer"`, la paleta por defecto, el
#'   color solo distingue lo que se destaca. Las demás asignan un color a cada
#'   región o categoría.
#' @param mostrar_leyenda Si es `TRUE`, muestra la leyenda cuando los colores
#'   distinguen categorías.
#' @param mostrar_puntos Si es `TRUE`, marca cada dato con un punto.
#' @param resaltar Regiones que se destacan, por código, nombre o grupo. Las
#'   demás quedan en gris.
#' @param label_indicador Con `"nombre"`, el rótulo es el nombre del indicador, y
#'   con `"codigo"`, su código.
#' @param gt Si es `TRUE`, devuelve una tabla con formato del paquete gt.
#' @param largo Si es `TRUE`, devuelve una fila por dato.
#' @param verbose Si es `TRUE`, informa los pasos de la lectura.
#' @name parametros
#' @keywords internal
NULL
