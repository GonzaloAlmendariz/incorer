#' incorer: datos y gráficos del Índice de Competitividad Regional
#'
#' El paquete lee la base abierta del INCORE, que publica el Instituto Peruano
#' de Economía (IPE), y ofrece cuatro familias de funciones:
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
#' Para consultar una región se usan [ficha_region()] e [informe_region()], y para
#' consultar el índice sin escribir código, [explorar_incore()].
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
