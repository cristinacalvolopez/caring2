# Paso 2 · Explorar ------------------------------------------------------------------------

# Texto de una variable (o de un conjunto de respuesta múltiple, «mr:nombre») en las listas, según «Nombres de las
# variables»: su etiqueta (o el nombre si no la tiene), solo el nombre, o el nombre y la etiqueta. Los conjuntos se
# llaman m.nombre, como en la lista de variables de Datos.
choice_label <- function(v, d, modo = "etiqueta") {
  if (startsWith(v, "mr:")) {
    s <- mrsets(d)[[sub("^mr:", "", v)]]
    return(nombre_mostrado(paste0("m.", sub("^mr:", "", v)), s$label, modo))
  }
  nombre_mostrado(v, attr(d[[v]], "label", exact = TRUE), modo)
}

mod_explorar_ui <- function(id) {
  ns <- NS(id)
  div(class = "c-main",
    div(class = "c-page-title",
      div(tags$h1("Explorar"),
          div(class = "text-2", c2("Elige las variables: caring2 propone el gráfico, la tabla y la prueba adecuados."))),
      seg_radio(ns("mode"), label = "Número de variables", c("Una variable" = "one", "Dos variables" = "two", "Tres variables" = "three"), selected = "one")
    ),
    div(class = "row g-4",
      div(class = "col-lg-3",
        div(class = "c-card c-card-pad",
          uiOutput(ns("vgroup_ui")),
          # Una variable: una sola se explora como siempre; con varias, una tabla conjunta (sin gráfico)
          conditionalPanel("input.mode == 'one'", ns = ns,
            selectizeInput(ns("vs"), "Variable o variables", choices = NULL, multiple = TRUE,
              options = list(placeholder = "Una, o varias para una tabla conjunta", plugins = list("remove_button"))),
            conditionalPanel("input.vgroup", ns = ns,
              actionLink(ns("vs_grupo"), "Añadir todas las del grupo", class = "small-2 d-block mb-2"))),
          conditionalPanel("input.mode != 'one'", ns = ns,
            selectInput(ns("v1"), "Variable en filas", choices = NULL),
            selectInput(ns("v2"), "Variable en columnas", choices = NULL),
            actionButton(ns("swap"), HTML("&#8646; Intercambiar filas y columnas"), class = "btn-light-c w-100 mb-3")),
          conditionalPanel("input.mode == 'three'", ns = ns,
            selectInput(ns("v3"), "Variable de control (una tabla por cada categoría)", choices = NULL)),
          uiOutput(ns("options")),
          selectInput(ns("weight"), "Ponderar por", choices = c("Sin ponderar" = "")),
          selectInput(ns("nombres"), "Nombres de las variables", choices = nombres_choices, selected = "etiqueta"))
      ),
      div(class = "col-lg-9",
        # con varias variables a la vez (tabla conjunta) no hay gráfico
        conditionalPanel("output.es_super != 'si'", ns = ns,
          div(class = "c-card c-card-pad mb-4",
            div(class = "d-flex flex-wrap justify-content-between align-items-start gap-2 mb-2",
              div(tags$h2(textOutput(ns("title"), inline = TRUE)),
                  div(class = "small-2", textOutput(ns("subtitle"), inline = TRUE))),
              div(class = "d-flex gap-2 align-items-center flex-wrap",
                div(class = "c-seg c-seg-sm", radioButtons(ns("view_mode"), "Tipo de gráfico", inline = TRUE,
                  c("Interactivo" = "interactivo", "Estático" = "estatico"), selected = "interactivo")),
                actionButton(ns("about"), "Sobre tus datos", class = "btn-light-c c-about-btn"),
                downloadButton(ns("dl_png"), "PNG", class = "btn-light-c", icon = NULL),
                downloadButton(ns("dl_html"), "HTML interactivo", class = "btn-light-c", icon = NULL),
                actionButton(ns("add_plot"), "+ Añadir al informe", class = "btn-primary"))),
            div(role = "figure", `aria-labelledby` = ns("title"), `aria-describedby` = ns("chart_desc"),
              conditionalPanel("input.view_mode == 'estatico'", ns = ns, plotOutput(ns("plot"), height = "460px")),
              conditionalPanel("input.view_mode != 'estatico'", ns = ns, plotly::plotlyOutput(ns("plotly"), height = "460px")),
              p(id = ns("chart_desc"), class = "visually-hidden",
                "Los mismos datos del gráfico están en la tabla de abajo. «Sobre tus datos» explica cómo leerlo.")))),
        div(class = "c-card c-card-pad",
          div(class = "d-flex flex-wrap justify-content-between align-items-center gap-2 mb-2",
            uiOutput(ns("tabla_head")),
            div(class = "d-flex gap-2",
              downloadButton(ns("dl_csv"), "CSV", class = "btn-light-c", icon = NULL),
              conditionalPanel("output.es_super == 'si'", ns = ns,
                downloadButton(ns("dl_xlsx"), "Excel", class = "btn-light-c", icon = NULL)),
              actionButton(ns("add_table"), "+ Añadir al informe", class = "btn-light-c"))),
          uiOutput(ns("stats")),
          uiOutput(ns("table")))
      )
    )
  )
}

mod_explorar_server <- function(id, ctx) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    data <- ctx$data

    # Grupo de variables: limita las listas a las de ese grupo
    output$vgroup_ui <- renderUI({
      g <- vgroups(data())
      if (!length(g)) return(NULL)
      selectInput(ns("vgroup"), "Grupo de variables", selected = isolate(input$vgroup) %||% "",
                  choices = c("Todas las variables" = "", stats::setNames(names(g), names(g))))
    })

    modo_nombres <- function() if (isTRUE(input$nombres %in% nombres_choices)) input$nombres else "etiqueta"

    # Las listas de variables: en el orden de los datos, con cada conjunto de respuesta múltiple (como m.nombre)
    # justo antes de su primera variable, igual que en la lista de Datos.
    var_choices <- function(d, mr = TRUE) {
      # las ocultas no se ofrecen; con un grupo elegido, solo las de ese grupo
      ch <- shown_vars(d)
      gsel <- input$vgroup %||% ""
      if (nzchar(gsel) && gsel %in% names(vgroups(d))) ch <- intersect(ch, vgroup_vars(d, gsel))
      ch <- ch[!vapply(d[ch], function(x) inherits(x, c("Date", "POSIXct")), logical(1))]
      pos <- as.numeric(match(ch, names(d)))
      sets <- mr_shown_sets(d)                       # los conjuntos ocultos no se ofrecen
      if (mr && length(sets)) {
        ch <- c(ch, paste0("mr:", names(sets)))
        pos <- c(pos, vapply(sets, function(s) {
          p <- suppressWarnings(min(match(s$vars, names(d)), na.rm = TRUE))
          if (is.finite(p)) p - 0.5 else ncol(d) + 1
        }, 0))
      }
      ch <- ch[order(pos)]
      stats::setNames(ch, vapply(ch, choice_label, "", d = d, modo = modo_nombres()))
    }
    valid_choice <- function(d, v) !is.null(v) && length(v) == 1 && !is.na(v) &&
      (v %in% names(d) || (startsWith(v, "mr:") && sub("^mr:", "", v) %in% names(mrsets(d))))

    observeEvent(list(data(), input$vgroup, input$mode, input$nombres), {
      d <- data()
      # con tres variables no se pueden usar conjuntos de respuesta múltiple
      ch <- var_choices(d, mr = !identical(input$mode, "three"))
      vars_only <- ch[!startsWith(ch, "mr:")]
      # «Una variable»: su selector es el de varias; v1 sigue a la primera (para cuando se pase a dos o tres variables)
      ch_vs <- var_choices(d, mr = TRUE)
      previas <- Filter(function(v) valid_choice(d, v), setdiff(input$vs, unname(ch_vs)))   # se conservan aunque cambie el grupo
      if (length(previas)) ch_vs <- c(ch_vs, stats::setNames(previas, vapply(previas, choice_label, "", d = d, modo = modo_nombres())))
      sel_vs <- intersect(input$vs, unname(ch_vs))
      if (!length(sel_vs) && !length(input$vs)) sel_vs <- unname(vars_only[min(2, length(vars_only))])
      updateSelectizeInput(session, "vs", choices = ch_vs, selected = sel_vs)
      keep1 <- if (identical(input$mode, "one") && isTRUE(sel_vs[1] %in% ch)) sel_vs[1]
               else if (isTRUE(input$v1 %in% ch)) input$v1 else vars_only[min(2, length(vars_only))]
      keep2 <- if (isTRUE(input$v2 %in% ch)) input$v2 else vars_only[min(3, length(vars_only))]
      updateSelectInput(session, "v1", choices = ch, selected = keep1)
      updateSelectInput(session, "v2", choices = ch, selected = keep2)
      cats <- var_choices(d, mr = FALSE)[var_choices(d, mr = FALSE) %in% categorical_vars(d)]
      keep3 <- if (isTRUE(input$v3 %in% cats)) input$v3 else cats[min(1, length(cats))]
      updateSelectInput(session, "v3", choices = cats, selected = keep3)
      nums <- numeric_vars(d)
      wsel <- if (isTRUE(input$weight %in% nums)) input$weight else ""
      updateSelectInput(session, "weight", choices = c("Sin ponderar" = "", nums), selected = wsel)
    })

    # Las dos listas (una variable / filas) se mantienen de acuerdo en la primera variable, para no perderla al cambiar de modo
    observeEvent(input$vs, {
      if (identical(input$mode, "one") && length(input$vs) && !identical(input$v1, input$vs[1])) {
        updateSelectInput(session, "v1", selected = input$vs[1])
      }
    }, ignoreNULL = TRUE)
    observeEvent(input$v1, {
      if (!identical(input$mode, "one") && valid_choice(data(), input$v1) && !identical(input$vs[1], input$v1)) {
        updateSelectizeInput(session, "vs", selected = unique(c(input$v1, input$vs[-1])))
      }
    }, ignoreNULL = TRUE)

    # Todas las variables del grupo elegido (y los conjuntos formados solo por variables suyas)
    observeEvent(input$vs_grupo, {
      d <- data()
      g <- vgroup_vars(d, input$vgroup %||% "")
      g <- intersect(shown_vars(d, g), c(categorical_vars(d), numeric_vars(d)))
      sets <- Filter(function(s) all(s$vars %in% vgroup_vars(d, input$vgroup %||% "")), mr_shown_sets(d))
      claves <- var_choices(d, mr = TRUE)
      claves <- unname(claves)[unname(claves) %in% c(g, paste0("mr:", names(sets)))]
      updateSelectizeInput(session, "vs", selected = unique(c(input$vs, claves)))
    })

    # La primera variable elegida: en «Una variable», la primera de su lista; si no, la de «filas»
    v1_ <- reactive(if (identical(input$mode, "one")) input$vs[1] else input$v1)

    # Variables de la tabla conjunta: solo en «Una variable» y con más de una elegida. Si no, NULL: un resultado como siempre.
    super_vars <- reactive({
      d <- data()
      if (!identical(input$mode, "one")) return(NULL)
      vs <- unique(Filter(function(v) valid_choice(d, v), input$vs))
      if (length(vs) > 1) vs else NULL
    })
    output$es_super <- renderText(if (length(super_vars())) "si" else "no")      # lo leen los paneles condicionales
    outputOptions(output, "es_super", suspendWhenHidden = FALSE)

    # Tipo de combinación (una categórica, dos numéricas...) para ofrecer solo los gráficos que tienen sentido
    kind <- reactive({
      d <- data()
      req(valid_choice(d, v1_()))
      if (length(super_vars())) "super"
      else if (input$mode == "two") { req(valid_choice(d, input$v2)); chart_kind(d, v1_(), input$v2) }
      else if (input$mode == "three") {
        req(valid_choice(d, input$v2))
        k <- chart_kind(d, v1_(), input$v2)
        if (k %in% c("catcat", "numcat")) paste0(k, "3") else k
      }
      else chart_kind(d, v1_())
    })

    observeEvent(input$swap, {
      a <- input$v1; b <- input$v2
      req(a, b)
      updateSelectInput(session, "v1", selected = b)
      updateSelectInput(session, "v2", selected = a)
    })

    output$options <- renderUI({
      k <- kind()
      ch <- chart_choices(k)
      # ¿alguna de las variables elegidas es ordinal? Entonces se ofrece incluirlas en el orden
      d <- data()
      en_uso <- c(v1_(), if (input$mode != "one") input$v2, if (input$mode == "three") input$v3, super_vars())
      en_uso <- intersect(en_uso, names(d))
      con_ordinal <- length(en_uso) > 0 && any(vapply(d[en_uso], is.ordered, logical(1)))
      tagList(
        if (length(ch)) selectInput(ns("chart"), "Tipo de gráfico", ch,
                                    selected = if (isTRUE(isolate(input$chart) %in% ch)) isolate(input$chart) else ch[1]),
        # el orden por frecuencia solo tiene sentido si hay categorías que ordenar
        if (k %in% c("cat", "mr", "super", "catcat", "catcat3", "numcat", "numcat3", "mrcat", "mrmr", "mrnum")) tagList(
          selectInput(ns("orden"), "Orden de las categorías", orden_choices,
                      selected = isolate(input$orden) %||% "original"),
          conditionalPanel("input.orden == 'desc' || input.orden == 'asc'", ns = ns,
            checkboxInput(ns("finales"), "Dejar al final «NS/NC», «Otros» y similares",
                          value = !isFALSE(isolate(input$finales))),
            if (con_ordinal) checkboxInput(ns("ordinales"), "Incluir también las variables ordinales",
                                           value = isTRUE(isolate(input$ordinales)))),
          p(class = "c-hint", style = "margin-top:-8px",
            "Solo cambia la vista; los datos no se tocan. ",
            if (con_ordinal) "Las variables ordinales conservan el orden de su escala salvo que marques la casilla."
            else "Las variables ordinales conservan siempre el orden de su escala.")),
        if (identical(k, "super")) tagList(
          checkboxInput(ns("perdidos"), "Mostrar la fila de perdidos de cada variable",
                        value = !isFALSE(isolate(input$perdidos))),
          checkboxInput(ns("totales"), "Mostrar el total de cada variable", value = isTRUE(isolate(input$totales))),
          checkboxInput(ns("listwise"), "Usar solo los casos con datos en todas las variables",
                        value = isTRUE(isolate(input$listwise))),
          p(class = "c-hint", style = "margin-top:-8px",
            "Con esta casilla todas las variables se calculan sobre los mismos casos (los que no tienen ningún dato perdido) y no hay filas de perdidos.")),
        if (k %in% c("mrcat", "mrmr")) checkboxInput(ns("counts"), "Mostrar también los recuentos (n) en la tabla", value = isTRUE(isolate(input$counts))),
        if (k %in% c("catcat", "catcat3")) tagList(
          radioButtons(ns("pct"), "Porcentajes",
            c("Verticales (cada columna suma 100 %)" = "col", "Horizontales (cada fila suma 100 %)" = "row",
              "Sobre el total" = "total"),
            selected = isolate(input$pct) %||% "col"),
          checkboxInput(ns("counts"), "Mostrar también los recuentos (n) en la tabla", value = isTRUE(isolate(input$counts)))))
    })

    result <- reactive({
      d <- data()
      req(valid_choice(d, v1_()))
      if (input$mode != "one") req(valid_choice(d, input$v2))
      if (input$mode == "three") req(input$v3 %in% names(d))
      tryCatch(explore_from_spec(d, explore_spec()), error = function(e) list(error = error_es(e)))
    })

    output$title <- renderText({ r <- result(); r$title %||% "" })
    output$subtitle <- renderText({ r <- result(); r$subtitle %||% "" })

    output$plot <- renderPlot({
      r <- result()
      validate(need(is.null(r$error), r$error))
      validate(need(!is.null(r$plot), "Esta variable no tiene gráfico."))
      r$plot
    }, res = 110, alt = function() {
      r <- result()
      paste0("Gráfico: ", r$title %||% "", ". Los datos están en la tabla de abajo.")
    })

    observeEvent(input$about, {
      about_modal(tryCatch(explain_explore(data(), explore_spec(), result()),
                           error = function(e) p("No se ha podido preparar la explicación: ", error_es(e))))
    })

    output$plotly <- plotly::renderPlotly({
      req(!identical(input$view_mode, "estatico"))
      r <- result()
      validate(need(is.null(r$error), r$error))
      validate(need(!is.null(r$plot), "Esta variable no tiene gráfico."))
      to_plotly(r)
    })

    output$dl_html <- downloadHandler(
      filename = function() paste0(safe_filename(result()$title), ".html"),
      content = function(file) {
        r <- result()
        if (is.null(r$plot)) stop("Este resultado no tiene gráfico.")
        save_plotly_html(to_plotly(r), file, title = r$title)
      }
    )

    output$stats <- renderUI({
      r <- result()
      if (!is.null(r$error)) return(div(class = "c-msg-error", r$error))
      if (nzchar(r$stats %||% "")) div(class = "c-stats mb-3", r$stats)
    })

    # Cabecera de la tabla: con varias variables no hay gráfico, así que el título y el subtítulo van aquí
    output$tabla_head <- renderUI({
      r <- result()
      if (length(super_vars()) && is.null(r$error)) div(tags$h2(r$title), div(class = "small-2", r$subtitle))
      else tags$h2("Tabla")
    })

    output$table <- renderUI({
      r <- result()
      req(is.null(r$error))
      if (identical(r$kind, "super")) {
        return(div(style = "overflow-x:auto",
                   html_table(r$table, num_cols = names(r$table)[-1])))
      }
      dir_note <- if (input$mode == "two" && identical(kind(), "mrcat")) {
        "↓ % de casos de cada grupo: las columnas suman más de 100 % porque se puede marcar más de una opción."
      } else if (input$mode == "two" && identical(kind(), "mrmr")) {
        "→ % de los casos que marcan la opción de cada fila: las filas suman más de 100 % porque se puede marcar más de una opción."
      } else if (input$mode != "one" && kind() %in% c("catcat", "catcat3")) {
        switch(input$pct %||% "col",
          col = "↓ Porcentajes verticales: cada columna suma 100 % (fila Total).",
          row = "→ Porcentajes horizontales: cada fila suma 100 % (columna Total).",
          "Porcentajes sobre el total: todas las casillas juntas suman 100 %.")
      }
      tagList(
        if (!is.null(dir_note)) div(class = "c-dir-note", dir_note),
        div(style = "overflow-x:auto", html_table(r$table, total_last = identical(r$table[[1]][nrow(r$table)], "Total"))))
    })

    explore_spec <- function() {
      sv <- super_vars()
      list(mode = input$mode, v1 = v1_(), v2 = if (input$mode != "one") input$v2, nombres = modo_nombres(),
           v3 = if (input$mode == "three") input$v3, vars = sv,
           perdidos = if (length(sv)) !isFALSE(input$perdidos), totales = if (length(sv)) isTRUE(input$totales),
           listwise = if (length(sv)) isTRUE(input$listwise),
           weight = if (nzchar(input$weight %||% "")) input$weight, pct = input$pct %||% "col",
           chart = input$chart, counts = isTRUE(input$counts), orden = input$orden %||% "original",
           finales = !isFALSE(input$finales), ordinales = isTRUE(input$ordinales))
    }

    add_result <- function(kind) {
      if (!ctx$can_edit()) return(showNotification("Proyecto de solo lectura.", type = "error"))
      r <- result()
      if (!is.null(r$error)) return()
      png <- tempfile(fileext = ".png")
      on.exit(unlink(png))
      if (kind == "grafico") {
        if (is.null(r$plot)) return(showNotification("Este resultado no tiene gráfico.", type = "error"))
        save_plot_png(r$plot, png)
      } else {
        save_table_png(r$table, r$title, png)
      }
      # Se guarda la receta del resultado (variables y opciones), no el objeto gráfico:
      # ocupa unos pocos KB y permite volver a dibujarlo (p. ej., con otros colores).
      obj <- list(table = r$table, subtitle = r$subtitle, stats = r$stats, spec = explore_spec())
      # versión interactiva para verlo así en los informes (las descargas usan la imagen)
      if (kind == "grafico") obj$fig <- tryCatch(plotly_figure_json(to_plotly(r)), error = function(e) "")
      save_result(ctx$proj$dir, kind, r$title, obj, png = png, source = "Explorar", data_hash = recipe_hash(ctx$proj$recipe))
      ctx$results_changed()
      if (!avisar_sin_imagen(png, if (kind == "grafico") "El gráfico" else "La tabla"))
        showNotification(paste(if (kind == "grafico") "Gráfico" else "Tabla", "añadido a los resultados del proyecto. Lo encontrarás en Informes."),
                         type = "message")
    }
    observeEvent(input$add_plot, add_result("grafico"))
    observeEvent(input$add_table, add_result("tabla"))

    output$dl_png <- downloadHandler(
      filename = function() paste0(safe_filename(result()$title), ".png"),
      content = function(file) save_plot_png(result()$plot, file)
    )
    output$dl_csv <- downloadHandler(
      filename = function() paste0(safe_filename(result()$title), ".csv"),
      content = function(file) {
        r <- result()
        # la tabla conjunta lleva el nombre de la variable en todas sus filas, para poder filtrarla
        utils::write.csv(r$plana %||% r$table, file, row.names = FALSE, fileEncoding = "UTF-8")
      }
    )
    output$dl_xlsx <- downloadHandler(
      filename = function() paste0(safe_filename(result()$title), ".xlsx"),
      content = function(file) {
        r <- result()
        if (!identical(r$kind, "super")) stop("Solo la tabla de varias variables se descarga en Excel.")
        export_super_xlsx(r, file)
      }
    )
  })
}
