# Tablas ------------------------------------------------------------------------

.a_lo_ancho <- function(df) {
  ancha <- tidyr::pivot_wider(df[c("region", "columna", "valor")],
                              names_from = "columna", values_from = "valor")
  ancha <- ancha[c("region", levels(droplevels(df$columna)))]
  ancha[order(.simplificar(ancha$region)), ]
}

.formato_gt <- function(tabla, titulo, subtitulo, nota) {
  letras <- c("Inter", "system-ui", "Segoe UI", "Roboto", "sans-serif")
  gt::gt(tabla) |>
    gt::tab_header(title = titulo, subtitle = subtitulo) |>
    gt::cols_label(region = "Región") |>
    gt::cols_align("left", columns = "region") |>
    gt::sub_missing(missing_text = "s. d.") |>
    gt::tab_source_note(nota) |>
    gt::opt_align_table_header("left") |>
    gt::opt_table_font(font = letras) |>
    gt::tab_style(
      gt::cell_text(font = c("Literata", "Georgia", "serif"), weight = 600,
                    color = .color[["tinta"]]),
      gt::cells_title("title")
    ) |>
    gt::tab_style(gt::cell_text(color = .color[["tinta2"]]),
                  list(gt::cells_title("subtitle"), gt::cells_column_labels())) |>
    gt::tab_style(gt::cell_text(color = .color[["tinta3"]]),
                  gt::cells_source_notes()) |>
    gt::tab_style(gt::cell_text(weight = 500),
                  gt::cells_body(columns = "region")) |>
    gt::tab_options(
      table.font.size = gt::px(14),
      table.font.color = .color[["tinta"]],
      heading.title.font.size = gt::px(21),
      heading.title.font.weight = "bold",
      heading.border.bottom.style = "hidden",
      column_labels.font.size = gt::px(13),
      column_labels.border.top.style = "hidden",
      column_labels.border.bottom.color = .color[["tinta"]],
      table.border.top.style = "hidden",
      table.border.bottom.style = "hidden",
      table_body.hlines.color = .color[["suave"]],
      table_body.border.bottom.color = .color[["suave"]],
      data_row.padding = gt::px(7),
      source_notes.font.size = gt::px(12)
    )
}

#' Tabla del puntaje general por edición
#'
#' @inheritParams parametros
#' @return Un tibble con una columna `puntaje_AAAA` por edición, o una tabla gt.
#' @examples
#' \dontrun{
#' general_tabla(2023:2025, regiones = "gr_norte")
#' general_tabla(2020:2025, gt = TRUE)
#' }
#' @export
general_tabla <- function(ediciones = NULL,
                          regiones = "ALL",
                          usar_codigos = TRUE,
                          incluir_peru = FALSE,
                          gt = FALSE) {
  ediciones <- .varias_ediciones(ediciones)
  df <- .datos("puntaje", ediciones, "GEN", "GEN", regiones, usar_codigos,
               incluir_peru)
  df$valor <- round(df$valor, 2)
  df$columna <- factor(paste0("puntaje_", df$edicion),
                       paste0("puntaje_", ediciones))
  tabla <- .a_lo_ancho(df)
  if (!isTRUE(gt)) return(tabla)

  .requiere("gt", "dar formato a las tablas")
  columnas <- setdiff(names(tabla), "region")
  .formato_gt(tabla, "Índice de Competitividad Regional",
              paste0("Puntaje general (0 a 10), ", .con_edicion(ediciones)),
              .fuente_ipe()) |>
    gt::fmt_number(columns = dplyr::all_of(columnas), decimals = 2) |>
    gt::cols_label(.list = stats::setNames(
      as.list(sub("puntaje_", "", columnas)), columnas
    ))
}

#' Tabla del puntaje general o de los pilares
#'
#' Con `modo = "general"` equivale a [general_tabla()]. Con `modo = "pilares"`
#' muestra los seis pilares de una edición.
#'
#' @inheritParams parametros
#' @param modo `"general"` o `"pilares"`. El modo `"pilares"` admite una sola
#'   edición.
#' @param largo Con `modo = "pilares"`, si es `TRUE` devuelve una fila por
#'   región y pilar.
#' @return Un tibble o una tabla gt.
#' @examples
#' \dontrun{
#' ind_tabla(2025, modo = "pilares", gt = TRUE)
#' }
#' @export
ind_tabla <- function(ediciones = NULL,
                      regiones = "ALL",
                      modo = c("general", "pilares"),
                      largo = FALSE,
                      usar_codigos = TRUE,
                      gt = FALSE,
                      verbose = FALSE,
                      incluir_peru = FALSE) {
  modo <- .elegir(modo, c("general", "pilares"))
  if (modo == "general") {
    return(general_tabla(ediciones, regiones, usar_codigos, incluir_peru, gt))
  }
  edicion <- .validar_ediciones(ediciones, .ediciones_base(), "ediciones",
                                maximo = 1L)
  df <- .datos("puntaje", edicion, .pilares, "GEN", regiones, usar_codigos,
               incluir_peru, verbose)
  df$valor <- round(df$valor, 2)
  df$columna <- factor(.nombre_pilar(df$pilar_cod), .nombre_pilar(.pilares))
  if (isTRUE(largo) && !isTRUE(gt)) {
    df <- df[order(.simplificar(df$region), df$columna), ]
    return(tibble::tibble(region = df$region, pilar = df$columna,
                          valor = df$valor))
  }
  tabla <- .a_lo_ancho(df)
  if (!isTRUE(gt)) return(tabla)

  .requiere("gt", "dar formato a las tablas")
  .formato_gt(tabla, "Índice de Competitividad Regional",
              paste0("Puntaje por pilar (0 a 10), INCORE ", edicion),
              .fuente_ipe()) |>
    gt::fmt_number(columns = -"region", decimals = 2)
}

#' Tablas de los indicadores de un pilar
#'
#' `indc_tabla()` devuelve los puntajes de 0 a 10 y `valor_tabla()`, los valores
#' en su unidad original.
#'
#' @inheritParams parametros
#' @param pilar Pilar, por código o nombre. Se puede omitir si `indicadores`
#'   nombra los indicadores.
#' @return Un tibble con una columna por indicador y edición, como `EDU2_2025`.
#'   Con `largo = TRUE`, una fila por región, edición e indicador. Con
#'   `gt = TRUE`, una tabla gt.
#' @examples
#' \dontrun{
#' indc_tabla(2025, "EDU")
#' valor_tabla(2024:2025, "EDU", indicadores = c("EDU2", "EDU3"), gt = TRUE)
#' }
#' @export
indc_tabla <- function(ediciones = NULL,
                       pilar,
                       indicadores = "ALL",
                       regiones = "ALL",
                       usar_codigos = TRUE,
                       incluir_peru = FALSE,
                       largo = FALSE,
                       gt = FALSE,
                       verbose = FALSE) {
  if (missing(pilar)) pilar <- NULL
  .tabla_indicadores("puntaje", .varias_ediciones(ediciones), pilar,
                     indicadores, regiones, usar_codigos, incluir_peru, largo,
                     gt, verbose)
}

#' @rdname indc_tabla
#' @export
valor_tabla <- function(ediciones = NULL,
                        pilar,
                        indicadores = "ALL",
                        regiones = "ALL",
                        usar_codigos = TRUE,
                        incluir_peru = FALSE,
                        largo = FALSE,
                        gt = FALSE,
                        verbose = FALSE) {
  if (missing(pilar)) pilar <- NULL
  .tabla_indicadores("valor", .varias_ediciones(ediciones), pilar, indicadores,
                     regiones, usar_codigos, incluir_peru, largo, gt, verbose)
}

.tabla_indicadores <- function(tipo, ediciones, pilar, indicadores, regiones,
                               usar_codigos, incluir_peru, largo, gt, verbose) {
  pilar <- .pilar_de(pilar, indicadores, usar_codigos)
  codigos <- .indicadores_pilar(indicadores, pilar, usar_codigos)
  df <- .datos(tipo, ediciones, pilar, codigos, regiones, usar_codigos,
               incluir_peru, verbose)
  if (tipo == "puntaje") df$valor <- round(df$valor, 2)

  if (isTRUE(largo)) {
    df <- df[order(.simplificar(df$region), df$edicion, df$ind_cod), ]
    return(if (tipo == "puntaje") {
      tibble::tibble(region = df$region, edicion = df$edicion,
                     indicador = df$ind_cod, valor = df$valor)
    } else {
      df[c("region", "edicion", "indicador", "valor", "unidad", "fuente")]
    })
  }

  orden <- expand.grid(ind = codigos, ed = ediciones, stringsAsFactors = FALSE)
  orden$columna <- paste0(orden$ind, "_", orden$ed)
  df$columna <- factor(paste0(df$ind_cod, "_", df$edicion), orden$columna)
  tabla <- .a_lo_ancho(df)
  if (!isTRUE(gt)) return(tabla)

  .requiere("gt", "dar formato a las tablas")
  columnas <- setdiff(names(tabla), "region")
  orden <- orden[match(columnas, orden$columna), ]
  salida <- .formato_gt(
    tabla, .nombre_pilar(pilar),
    paste0(if (tipo == "puntaje") "Puntaje por indicador (0 a 10)"
           else "Valor por indicador", ", ", .con_edicion(ediciones)),
    .nota_fuente(df, tipo)
  )
  for (i in seq_along(columnas)) {
    unidad <- df$unidad[match(orden$ind[i], df$ind_cod)]
    salida <- gt::fmt(
      salida, columns = dplyr::all_of(columnas[i]),
      fns = local({
        u <- unidad
        function(x) .formato_valor(x, u)
      })
    )
  }
  # Unidades que el dato no muestra. Los porcentajes, los soles y las horas sí.
  if (tipo == "valor") {
    unidades <- df$unidad[match(codigos, df$ind_cod)]
    for (i in which(.tipo_unidad(unidades) %in% c("numero", "puntos", "centavos"))) {
      salida <- gt::tab_source_note(salida, paste0(
        .nombre_indicador(codigos[i]), ": ", .minuscula(unidades[i]), "."
      ))
    }
  }
  salida <- gt::cols_label(salida, .list = stats::setNames(
    as.list(.nombre_indicador(orden$ind)), columnas
  ))
  if (length(ediciones) > 1) {
    for (ed in unique(orden$ed)) {
      salida <- gt::tab_spanner(salida, label = as.character(ed),
                                columns = dplyr::all_of(columnas[orden$ed == ed]))
    }
  }
  salida
}
