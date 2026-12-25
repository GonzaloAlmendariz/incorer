# Explorador interactivo -----------------------------------------------------------

#' Explorador interactivo
#'
#' Abre una aplicación en el navegador para consultar el índice sin escribir
#' código. Tiene seis secciones: panorama, región, comparación, relación entre
#' indicadores, simulador y datos. Usa la base elegida con [incore_base()].
#'
#' @param ... Argumentos de [shiny::shinyApp()], por ejemplo
#'   `options = list(port = 4000)`.
#' @return Una aplicación de shiny. En la consola se abre al imprimirla.
#' @examples
#' \dontrun{
#' explorar_incore()
#' }
#' @export
explorar_incore <- function(...) {
  .requiere("shiny", "abrir el explorador")
  .requiere("bslib", "abrir el explorador")
  .requiere("patchwork", "componer la ficha de cada región")
  shiny::shinyApp(.explorador_ui(), .explorador_server, ...)
}

.explorador_opciones <- function() {
  dic <- catalogo_indicadores()
  dic <- dic[dic$codigo != "GEN", ]
  por_pilar <- lapply(.pilares, function(p) {
    propios <- dic[dic$pilar_cod == p, ]
    stats::setNames(as.list(propios$codigo), propios$etiqueta)
  })
  names(por_pilar) <- .nombre_pilar(.pilares)
  regiones <- setdiff(catalogo_region()$nombre, "Perú")
  list(
    ediciones = rev(.ediciones_base()),
    pilares = stats::setNames(as.list(.pilares), .nombre_pilar(.pilares)),
    indicadores = por_pilar,
    regiones = regiones
  )
}

.explorador_ui <- function() {
  op <- .explorador_opciones()
  edicion <- function(id) {
    shiny::selectInput(id, "Edición", op$ediciones)
  }
  region <- function(id, etiqueta, elegida, ...) {
    shiny::selectInput(id, etiqueta, op$regiones, elegida, ...)
  }
  grafico <- function(id, alto = "620px") {
    bslib::card(
      full_screen = TRUE,
      shiny::plotOutput(id, height = alto)
    )
  }
  tema <- bslib::bs_theme(
    version = 5, bg = "#FFFFFF", fg = .color[["tinta"]], primary = "#A0134F",
    secondary = "#7486EE",
    base_font = bslib::font_collection("Inter", "system-ui", "Segoe UI",
                                       "Roboto", "sans-serif"),
    heading_font = bslib::font_collection("Literata", "Georgia", "serif"),
    "border-color" = "#E5DADF", "navbar-bg" = "#B9C4F8"
  )

  bslib::page_navbar(
    title = "Explorador del INCORE",
    window_title = "Explorador del INCORE",
    theme = tema,
    lang = "es",
    fillable = FALSE,
    bslib::nav_panel(
      "Panorama",
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          edicion("pan_edicion"),
          shiny::selectInput("pan_dato", "Dato", c(
            list("Puntaje general" = "GEN",
                 "Pilares" = op$pilares), op$indicadores
          )),
          shiny::conditionalPanel(
            "input.pan_dato.length === 4",
            shiny::radioButtons("pan_tipo", "Medida",
                                c("Valor" = "valor", "Puntaje" = "puntaje"))
          ),
          region("pan_resaltar", "Regiones destacadas", character(0),
                 multiple = TRUE)
        ),
        bslib::layout_columns(
          col_widths = bslib::breakpoints(sm = 12, xl = c(6, 6)),
          grafico("pan_mapa"), grafico("pan_barras")
        ),
        bslib::card(full_screen = TRUE,
                    shiny::plotOutput("pan_serie", height = "430px"))
      )
    ),
    bslib::nav_panel(
      "Región",
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          edicion("reg_edicion"),
          region("reg_region", "Región", "Cusco"),
          shiny::downloadButton("reg_informe", "Informe (HTML)"),
          shiny::downloadButton("reg_ficha", "Ficha (PNG)")
        ),
        grafico("reg_grafico", "780px"),
        bslib::card(bslib::card_header("Regiones con un perfil similar"),
                    shiny::tableOutput("reg_similares"))
      )
    ),
    bslib::nav_panel(
      "Comparación",
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          edicion("com_edicion"),
          region("com_regiones", "Regiones (hasta 6)",
                 c("Arequipa", "Cusco", "Puno"), multiple = TRUE),
          shiny::selectInput("com_pilar", "Pilar",
                             c("Todos los pilares" = "GEN", op$pilares))
        ),
        bslib::layout_columns(
          col_widths = bslib::breakpoints(sm = 12, xl = c(5, 7)),
          grafico("com_radar"), grafico("com_serie")
        )
      )
    ),
    bslib::nav_panel(
      "Relación",
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          edicion("rel_edicion"),
          shiny::selectInput("rel_x", "Eje horizontal", op$indicadores, "INF7"),
          shiny::selectInput("rel_y", "Eje vertical", op$indicadores, "LAB2"),
          region("rel_resaltar", "Regiones destacadas", character(0),
                 multiple = TRUE)
        ),
        grafico("rel_grafico"),
        shiny::textOutput("rel_nota")
      )
    ),
    bslib::nav_panel(
      "Simulador",
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          edicion("sim_edicion"),
          region("sim_region", "Región", "Puno"),
          shiny::selectizeInput(
            "sim_ind", "Indicadores (hasta 5)", op$indicadores,
            c("SAL2", "INF2"), multiple = TRUE, options = list(maxItems = 5)
          ),
          shiny::uiOutput("sim_valores")
        ),
        bslib::card(bslib::card_header("Puntaje simulado"),
                    shiny::tableOutput("sim_tabla")),
        shiny::p(
          "El cálculo cambia solo los indicadores elegidos y mantiene igual",
          "todo lo demás, también en las otras regiones."
        )
      )
    ),
    bslib::nav_panel(
      "Datos",
      bslib::layout_sidebar(
        sidebar = bslib::sidebar(
          edicion("dat_edicion"),
          shiny::selectInput("dat_pilar", "Pilar", op$pilares),
          shiny::radioButtons("dat_tipo", "Medida",
                              c("Valor" = "valor", "Puntaje" = "puntaje")),
          shiny::downloadButton("dat_csv", "Descargar (CSV)")
        ),
        bslib::card(full_screen = TRUE, shiny::tableOutput("dat_tabla"))
      )
    ),
    footer = shiny::div(
      class = "container-fluid small text-muted py-3",
      "Fuente: INCORE, Instituto Peruano de Economía (IPE). ",
      "Aplicación del paquete incorer, independiente del IPE."
    )
  )
}

.paso_control <- function(fila, actual) {
  10^floor(log10(diff(range(fila$puntaje_0, fila$puntaje_10, actual)) / 50))
}

.redondear_paso <- function(x, paso) round(x / paso) * paso

.explorador_server <- function(input, output, session) {
  num <- function(id) as.integer(input[[id]])
  # Muestra el motivo cuando no hay datos, en lugar de un error de R.
  mostrar <- function(expresion) {
    tryCatch(
      suppressMessages(expresion),
      error = function(e) {
        shiny::validate(shiny::need(FALSE, conditionMessage(e)))
      }
    )
  }
  dibujar <- function(expresion, res = 96) {
    expresion <- substitute(expresion)
    entorno <- parent.frame()
    shiny::renderPlot(mostrar(eval(expresion, entorno)), res = res)
  }
  vacio <- function(x) if (length(x)) x else NULL

  # Panorama
  es_indicador <- shiny::reactive(nchar(input$pan_dato) == 4)
  con_valor <- shiny::reactive(es_indicador() && input$pan_tipo == "valor")
  pilar_pan <- shiny::reactive({
    if (input$pan_dato == "GEN") NULL else input$pan_dato
  })
  output$pan_mapa <- dibujar({
    if (!es_indicador()) {
      general_mapa(num("pan_edicion"), pilar = pilar_pan(),
                   etiquetas = "region")
    } else {
      f <- if (con_valor()) valor_mapa else indc_mapa
      f(num("pan_edicion"), input$pan_dato, etiquetas = "region")
    }
  })
  output$pan_barras <- dibujar({
    resaltar <- vacio(input$pan_resaltar)
    if (!es_indicador()) {
      general_barras(num("pan_edicion"), pilar = pilar_pan(),
                     resaltar = resaltar)
    } else {
      f <- if (con_valor()) valor_barras else indc_barras
      f(num("pan_edicion"), indicador = input$pan_dato, resaltar = resaltar)
    }
  })
  output$pan_serie <- dibujar({
    resaltar <- vacio(input$pan_resaltar)
    ediciones <- .ediciones_base()
    if (!es_indicador()) {
      if (is.null(pilar_pan())) {
        general_largo(ediciones, resaltar = resaltar)
      } else {
        general_largo(ediciones, modo = "pilares", pilares = pilar_pan(),
                      resaltar = resaltar)
      }
    } else {
      f <- if (con_valor()) valor_largo else indc_largo
      f(ediciones, substr(input$pan_dato, 1, 3), indicadores = input$pan_dato,
        resaltar = resaltar)
    }
  })

  # Región
  ficha <- shiny::reactive(ficha_region(input$reg_region, num("reg_edicion")))
  output$reg_grafico <- dibujar(ficha())
  output$reg_similares <- shiny::renderTable(mostrar({
    tabla <- regiones_similares(input$reg_region, num("reg_edicion"))
    names(tabla) <- c("Región", "Distancia", .nombre_pilar(.pilares))
    tabla
  }))
  nombre <- function(ext) {
    paste0("incore-", input$reg_edicion, "-",
           gsub("[^a-z0-9]+", "-", .simplificar(input$reg_region)), ".", ext)
  }
  output$reg_informe <- shiny::downloadHandler(
    function() nombre("html"),
    function(file) {
      temporal <- tempfile(fileext = ".html")
      informe_region(input$reg_region, num("reg_edicion"), temporal,
                     abrir = FALSE)
      file.copy(temporal, file, overwrite = TRUE)
    }
  )
  output$reg_ficha <- shiny::downloadHandler(
    function() nombre("png"),
    function(file) {
      ggplot2::ggsave(file, ficha(), device = "png", width = 10, height = 8,
                      dpi = 200)
    }
  )

  # Comparación
  output$com_radar <- dibujar({
    shiny::validate(shiny::need(input$com_regiones,
                                "Selecciona al menos una región."))
    if (input$com_pilar == "GEN") {
      general_radar(num("com_edicion"), utils::head(input$com_regiones, 6))
    } else {
      indc_radar(num("com_edicion"), input$com_pilar,
                 regiones = utils::head(input$com_regiones, 6),
                 etiquetas_indicadores = "nombre")
    }
  })
  output$com_serie <- dibujar({
    shiny::validate(shiny::need(input$com_regiones,
                                "Selecciona al menos una región."))
    elegidas <- utils::head(input$com_regiones, 6)
    if (input$com_pilar == "GEN") {
      general_largo(.ediciones_base(), elegidas, modo = "pilares")
    } else {
      indc_largo(.ediciones_base(), input$com_pilar, regiones = elegidas)
    }
  })

  # Relación
  output$rel_grafico <- dibujar(
    bivalor_dispersion(num("rel_edicion"), input$rel_x, input$rel_y,
                       highlight_regiones = as.character(input$rel_resaltar))
  )
  output$rel_nota <- shiny::renderText(mostrar({
    par <- .par_indicadores(num("rel_edicion"), input$rel_x, input$rel_y, "ALL",
                            TRUE, FALSE)$datos
    x <- par[par$ind_cod == input$rel_x, ]
    y <- par$valor[par$ind_cod == input$rel_y][
      match(x$region, par$region[par$ind_cod == input$rel_y])
    ]
    sprintf(paste("Correlación de Spearman: %.2f, con %d regiones. Mide si",
                  "los indicadores varían juntos y no permite concluir que",
                  "uno cause el otro."),
            stats::cor(x$valor, y, method = "spearman", use = "complete.obs"),
            sum(!is.na(x$valor) & !is.na(y)))
  }))

  # Simulador
  perfil <- shiny::reactive(
    .perfil_region(input$sim_region, num("sim_edicion"))
  )
  escala <- shiny::reactive(escala_indicadores(num("sim_edicion")))
  output$sim_valores <- shiny::renderUI({
    df <- perfil()
    limites <- escala()
    lapply(input$sim_ind, function(i) {
      actual <- df$valor[df$ind_cod == i]
      fila <- limites[limites$codigo == i, ]
      if (!length(actual) || is.na(actual) || !nrow(fila)) {
        return(shiny::p(paste0(.nombre_indicador(i), ": sin dato en esta ",
                               "edición.")))
      }
      # El rango incluye los límites de la escala y el valor de la región.
      rango <- range(fila$puntaje_0, fila$puntaje_10, actual)
      paso <- .paso_control(fila, actual)
      shiny::sliderInput(
        paste0("sim_", i),
        paste0(.nombre_indicador(i), ". Actual: ",
               .formato_valor(actual, fila$unidad)),
        min = floor(rango[1] / paso) * paso,
        max = ceiling(rango[2] / paso) * paso,
        value = .redondear_paso(actual, paso), step = paso
      )
    })
  })
  output$sim_tabla <- shiny::renderTable(mostrar({
    df <- perfil()
    limites <- escala()
    cambios <- unlist(lapply(input$sim_ind, function(i) {
      valor <- input[[paste0("sim_", i)]]
      if (is.null(valor) || !i %in% df$ind_cod[!is.na(df$valor)]) return(NULL)
      # El control redondea. Sin moverlo se conserva el dato exacto.
      actual <- df$valor[df$ind_cod == i]
      fila <- limites[limites$codigo == i, ]
      paso <- .paso_control(fila, actual)
      if (abs(valor - .redondear_paso(actual, paso)) < paso / 2) valor <- actual
      stats::setNames(valor, i)
    }))
    shiny::validate(shiny::need(length(cambios),
                                "Selecciona al menos un indicador."))
    tabla <- simular_puntaje(num("sim_edicion"), input$sim_region, cambios)
    data.frame(
      Nivel = tabla$nivel, Nombre = tabla$nombre,
      `Puntaje actual` = tabla$puntaje_actual,
      `Puntaje simulado` = tabla$puntaje_simulado,
      Diferencia = round(tabla$puntaje_simulado - tabla$puntaje_actual, 2) + 0,
      `Puesto actual` = tabla$puesto_actual,
      `Puesto simulado` = tabla$puesto_simulado,
      check.names = FALSE
    )
  }))

  # Datos
  tabla <- shiny::reactive({
    f <- if (input$dat_tipo == "valor") valor_tabla else indc_tabla
    f(num("dat_edicion"), input$dat_pilar)
  })
  output$dat_tabla <- shiny::renderTable(mostrar({
    df <- tabla()
    codigos <- sub("_\\d{4}$", "", names(df)[-1])
    names(df) <- c("Región", .nombre_indicador(codigos))
    df
  }), digits = 2)
  output$dat_csv <- shiny::downloadHandler(
    function() paste0("incore-", input$dat_edicion, "-", input$dat_pilar, "-",
                      input$dat_tipo, ".csv"),
    function(file) utils::write.csv(tabla(), file, row.names = FALSE,
                                    fileEncoding = "UTF-8")
  )
}
