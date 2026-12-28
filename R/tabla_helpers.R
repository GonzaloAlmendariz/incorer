.a_lo_ancho <- function(df) {
  ancha <- tidyr::pivot_wider(df[c("region", "columna", "valor")],
                              names_from = "columna", values_from = "valor")
  ancha <- ancha[c("region", levels(droplevels(df$columna)))]
  ancha[order(.simplificar(ancha$region)), ]
}

.formato_gt <- function(tabla, titulo, subtitulo, nota) {
  letras <- c("Inter", "system-ui", "Segoe UI", "Roboto", "sans-serif")
  # Quarto no traslada a Typst, su formato PDF, los pesos de letra escritos como número.
  en_typst <- isTRUE(getOption("knitr.in.progress")) && knitr::pandoc_to("typst")
  gt::gt(tabla) |>
    gt::tab_header(title = titulo, subtitle = subtitulo) |>
    gt::cols_label(region = "Región") |>
    gt::cols_align("left", columns = "region") |>
    gt::sub_missing(missing_text = "s. d.") |>
    gt::tab_source_note(nota) |>
    gt::opt_align_table_header("left") |>
    gt::opt_table_font(font = letras) |>
    gt::tab_style(
      gt::cell_text(font = c("Literata", "Georgia", "serif"),
                    weight = if (en_typst) "bold" else 600,
                    color = .color[["tinta"]]),
      gt::cells_title("title")
    ) |>
    gt::tab_style(gt::cell_text(color = .color[["tinta2"]]),
                  list(gt::cells_title("subtitle"), gt::cells_column_labels())) |>
    gt::tab_style(gt::cell_text(color = .color[["tinta3"]]),
                  gt::cells_source_notes()) |>
    gt::tab_style(gt::cell_text(weight = if (en_typst) "normal" else 500),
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

.tabla_indicadores <- function(tipo, ediciones, pilar, indicadores, regiones,
                               usar_codigos, incluir_peru, largo, gt, verbose) {

  # ---- Validaciones ----
  pilar   <- .pilar_de(pilar, indicadores, usar_codigos, varios = TRUE)
  # Sin `pilar`, una tabla puede reunir indicadores de varios.
  codigos <- if (length(pilar) > 1) .codigo_indicador(indicadores, usar_codigos) else
    .indicadores_pilar(indicadores, pilar, usar_codigos)

  # ---- Datos ----
  df <- .datos(
    tipo         = tipo,
    ediciones    = ediciones,
    pilar        = pilar,
    indicador    = codigos,
    regiones     = regiones,
    usar_codigos = usar_codigos,
    incluir_peru = incluir_peru,
    verbose      = verbose
  )
  es_puntaje <- tipo == "puntaje"
  if (es_puntaje) df <- dplyr::mutate(df, valor = round(.data$valor, 2))

  # ---- Formato largo: una fila por dato ----
  if (isTRUE(largo)) {
    df <- dplyr::arrange(df, .simplificar(.data$region), .data$edicion,
                         .data$ind_cod)
    return(if (es_puntaje) {
      dplyr::select(df, "region", "edicion", indicador = "ind_cod", "valor")
    } else {
      dplyr::select(df, "region", "edicion", "indicador", "valor", "unidad",
                    "fuente")
    })
  }

  # ---- Formato ancho: una columna por indicador y edición ----
  orden <- expand.grid(ind = codigos, ed = ediciones, stringsAsFactors = FALSE)
  orden$columna <- paste0(orden$ind, "_", orden$ed)
  df$columna <- factor(paste0(df$ind_cod, "_", df$edicion), orden$columna)
  tabla <- .a_lo_ancho(df)
  if (!isTRUE(gt)) return(tabla)

  # ---- Formato gt ----
  .requiere("gt", "dar formato a las tablas")
  columnas <- setdiff(names(tabla), "region")
  orden    <- orden[match(columnas, orden$columna), ]
  medida   <- if (es_puntaje) "Puntaje por indicador (0 a 10)" else
    "Valor por indicador"
  salida <- .formato_gt(
    tabla,
    titulo    = if (length(pilar) > 1) "Indicadores del INCORE" else .nombre_pilar(pilar),
    subtitulo = paste0(medida, ", ", .con_edicion(ediciones)),
    nota      = .nota_fuente(df, tipo)
  )
  # Cada columna se escribe en la unidad de su indicador.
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
  if (!es_puntaje) {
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
  # Con varias ediciones, un encabezado agrupa las columnas de cada una.
  if (length(ediciones) > 1) {
    for (ed in unique(orden$ed)) {
      salida <- gt::tab_spanner(salida, label = as.character(ed),
                                columns = dplyr::all_of(columnas[orden$ed == ed]))
    }
  }
  salida
}
