#' incorer: datos y gráficos del Índice de Competitividad Regional
#'
#' El paquete lee la base abierta del INCORE, que publica el Instituto Peruano
#' de Economía (IPE), y ofrece cuatro familias de tablas y gráficos:
#'
#' * `general_*`: puntaje general del índice y de sus seis pilares.
#' * `indc_*`: puntaje de 0 a 10 de cada indicador.
#' * `valor_*`: valor de cada indicador en su unidad original (porcentaje,
#'   soles, horas al día, entre otras).
#' * `bivalor_*`: relación entre dos o más indicadores, en su unidad original.
#'
#' La base se descarga una sola vez y se guarda en el equipo. Con
#' [incore_base()] se puede usar otra edición o un archivo propio.
#'
#' Otras funciones, según la consulta:
#'
#' * Una región: [ficha_region()], [informe_region()], [regiones_similares()] y
#'   [simular_puntaje()].
#' * Todas las regiones en una edición: [informe_edicion()].
#' * Cambios y diferencias: [general_puestos()], [general_cambio()], [brecha_regiones()],
#'   [cambio_region()], [cambio_indicadores()] y [diferencia_regiones()].
#' * Método del índice: [escala_indicadores()], [rango_puestos()], [comparar_metodos()] y
#'   [consistencia_pilares()].
#' * Códigos y fuentes: [catalogo_indicadores()], [buscar_indicador()],
#'   [fuentes_indicadores()] y [citar_incore()].
#' * El índice sin escribir código: [explorar_incore()].
#'
#' @keywords internal
#' @importFrom rlang .data .env
#' @importFrom sf st_as_sf
#' @importFrom utils modifyList
"_PACKAGE"

utils::globalVariables("where")

.incorer <- new.env(parent = emptyenv())
.incorer$grupos <- list()
.incorer$base <- NULL
.incorer$clave <- NULL
.incorer$tabla <- NULL
