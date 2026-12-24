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

# Selector múltiple de variables que respeta el orden en que se eligen y deja cambiarlo arrastrando los rectángulos
selector_ordenado <- function(id, label, placeholder) {
  selectizeInput(id, label, choices = NULL, multiple = TRUE, options = opciones_ordenadas(placeholder))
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
          # Una variable: una sola se explora como siempre; con varias, una tabla conjunta (sin gráfico)
          conditionalPanel("input.mode == 'one'", ns = ns,
            selector_ordenado(ns("vs"), "Variable o variables", "Una, o varias para una tabla conjunta"),
            uiOutput(ns("vs_grp_ui"))),
          # Dos variables: un solo selector por lado, con una o varias variables; con varias en algún lado, tabla amplia
          conditionalPanel("input.mode == 'two'", ns = ns,
            selector_ordenado(ns("fs"), "Variables en filas", "Una, o varias para una tabla amplia"),
            uiOutput(ns("fs_grp_ui")),
            selector_ordenado(ns("cs"), "Variables en columnas", "Una, o varias para una tabla amplia"),
            uiOutput(ns("cs_grp_ui"))),
          conditionalPanel("input.mode == 'three'", ns = ns,
            selectInput(ns("v1"), "Variable en filas", choices = NULL),
            selectInput(ns("v2"), "Variable en columnas", choices = NULL)),
          conditionalPanel("input.mode != 'one'", ns = ns,
            actionButton(ns("swap"), HTML("&#8646; Intercambiar filas y columnas"), class = "btn-light-c w-100 mb-3")),
          conditionalPanel("input.mode == 'three'", ns = ns,
            selectInput(ns("v3"), "Variable de control (una tabla por cada categoría)", choices = NULL)),
          uiOutput(ns("options")),
          selectInput(ns("weight"), "Ponderar por", choices = c("Sin ponderar" = "")),
          selectInput(ns("nombres"), "Nombres de las variables", choices = nombres_choices, selected = "etiqueta"))
      ),
      div(class = "col-lg-9",
        # con varias variables a la vez (tabla conjunta) no hay gráfico
        conditionalPanel("output.sin_grafico != 'si'", ns = ns,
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
              conditionalPanel("output.es_super == 'si' || output.es_cruces == 'si'", ns = ns,
                downloadButton(ns("dl_xlsx"), "Excel", class = "btn-light-c", icon = NULL)),
              actionButton(ns("add_table"), "+ Añadir al informe", class = "btn-light-c"))),
          # tabla amplia: qué variables de columna se ven (las que caben en la pantalla; el Excel y el CSV las llevan todas)
          conditionalPanel("output.es_cruces == 'si'", ns = ns,
            div(class = "c-seg mb-3", checkboxGroupInput(ns("cols_vis"), "Variables de columna que se muestran", choices = NULL, inline = TRUE))),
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

    # Grupos de variables: bajo cada selector múltiple, un desplegable que AÑADE a la selección las variables del grupo
    # (como en Analizar y en Datos); las listas siempre ofrecen todas las variables.
    output$vs_grp_ui <- renderUI(group_adder_ui(ns("vs_grp"), data()))
    output$fs_grp_ui <- renderUI(group_adder_ui(ns("fs_grp"), data()))
    output$cs_grp_ui <- renderUI(group_adder_ui(ns("cs_grp"), data()))

    modo_nombres <- function() if (isTRUE(input$nombres %in% nombres_choices)) input$nombres else "etiqueta"

    # Las listas de variables: en el orden de los datos, con cada conjunto de respuesta múltiple (como m.nombre)
    # justo antes de su primera variable, igual que en la lista de Datos.
    var_choices <- function(d, mr = TRUE) {
      ch <- shown_vars(d)                            # las ocultas no se ofrecen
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

    observeEvent(list(data(), input$mode, input$nombres), {
      d <- data()
      # con tres variables no se pueden usar conjuntos de respuesta múltiple
      ch <- var_choices(d, mr = !identical(input$mode, "three"))
      vars_only <- ch[!startsWith(ch, "mr:")]
      # «Una variable»: su selector es el de varias; v1 sigue a la primera (para cuando se pase a dos o tres variables)
      ch_vs <- var_choices(d, mr = TRUE)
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
      # «Dos variables»: filas y columnas aceptan varias; la primera de cada lado sigue a v1 y v2 (y viceversa)
      updateSelectizeInput(session, "fs", choices = ch, selected = unique(c(keep1, intersect(input$fs, unname(ch)))))
      updateSelectizeInput(session, "cs", choices = ch, selected = unique(c(keep2, intersect(input$cs, unname(ch)))))
      nums <- numeric_vars(d)
      wsel <- if (isTRUE(input$weight %in% nums)) input$weight else ""
      updateSelectInput(session, "weight", choices = c("Sin ponderar" = "", nums), selected = wsel)
    })

    # Las listas de los tres modos comparten la primera variable, para no perderla al cambiar de modo. La sincronización va
    # siempre en UN SOLO sentido, desde los selectores del modo que se está usando hacia los otros: si fuera en los dos, la
    # copia que vuelve con retraso (mientras se calcula la tabla) reescribiría lo que el usuario acaba de elegir.
    observeEvent(input$vs, {
      if (identical(input$mode, "one") && length(input$vs) && !identical(input$v1, input$vs[1])) {
        updateSelectInput(session, "v1", selected = input$vs[1])
      }
    }, ignoreNULL = TRUE)
    # en «Tres variables» mandan v1 y v2
    observeEvent(input$v1, {
      if (!identical(input$mode, "three") || !valid_choice(data(), input$v1)) return()
      if (!identical(input$vs[1], input$v1)) updateSelectizeInput(session, "vs", selected = unique(c(input$v1, input$vs[-1])))
      if (!identical(input$fs[1], input$v1)) updateSelectizeInput(session, "fs", selected = unique(c(input$v1, input$fs[-1])))
    }, ignoreNULL = TRUE)
    observeEvent(input$v2, {
      if (!identical(input$mode, "three") || !valid_choice(data(), input$v2)) return()
      if (!identical(input$cs[1], input$v2)) updateSelectizeInput(session, "cs", selected = unique(c(input$v2, input$cs[-1])))
    }, ignoreNULL = TRUE)
    # en «Dos variables» mandan la primera de filas (sobre v1 y «Una variable») y la de columnas (sobre v2)
    observeEvent(input$fs, {
      if (!identical(input$mode, "two") || !valid_choice(data(), input$fs[1])) return()
      if (!identical(input$v1, input$fs[1])) updateSelectInput(session, "v1", selected = input$fs[1])
      if (!identical(input$vs[1], input$fs[1])) updateSelectizeInput(session, "vs", selected = unique(c(input$fs[1], input$vs[-1])))
    }, ignoreNULL = TRUE)
    observeEvent(input$cs, {
      if (identical(input$mode, "two") && valid_choice(data(), input$cs[1]) && !identical(input$v2, input$cs[1])) {
        updateSelectInput(session, "v2", selected = input$cs[1])
      }
    }, ignoreNULL = TRUE)

    # Al elegir un grupo en el desplegable de un selector, se añaden a ese selector sus variables (y los conjuntos
    # formados solo por variables suyas). En columnas solo sirven las categóricas y los conjuntos. Las variables del
    # grupo quedan juntas y en su orden, detrás de las demás (también las suyas que ya estuvieran elegidas).
    anadir_grupo <- function(adder, target, solo_cat = FALSE) {
      observeEvent(input[[adder]], {
        g <- input[[adder]]
        req(nzchar(g))
        claves <- explorar_grupo_claves(data(), g, unname(var_choices(data(), mr = TRUE)), solo_cat)
        updateSelectizeInput(session, target, selected = c(setdiff(input[[target]], claves), claves))
        updateSelectInput(session, adder, selected = "")
        if (!length(claves)) showNotification("Ninguna variable de ese grupo sirve aquí.", type = "warning")
      }, ignoreInit = TRUE)
    }
    anadir_grupo("vs_grp", "vs")
    anadir_grupo("fs_grp", "fs")
    anadir_grupo("cs_grp", "cs", solo_cat = TRUE)

    # La primera variable elegida: en «Una variable», la primera de su lista; si no, la de «filas»
    # Variables de cada lado: en «Dos variables», las de los selectores múltiples; en «Tres variables», v1 y v2
    valid_vars <- function(x) as.character(unique(Filter(function(v) valid_choice(data(), v), x)))
    fil_ <- reactive(switch(input$mode %||% "one", one = input$vs[1], two = valid_vars(input$fs), three = input$v1))
    col_ <- reactive(switch(input$mode %||% "one", two = valid_vars(input$cs), three = input$v2))
    v1_ <- reactive(fil_()[1])
    v2_ <- reactive(col_()[1])

    # Variables de la tabla conjunta: solo en «Una variable» y con más de una elegida. Si no, NULL: un resultado como siempre.
    super_vars <- reactive({
      d <- data()
      if (!identical(input$mode, "one")) return(NULL)
      vs <- unique(Filter(function(v) valid_choice(d, v), input$vs))
      if (length(vs) > 1) vs else NULL
    })
    output$es_super <- renderText(if (length(super_vars())) "si" else "no")      # lo leen los paneles condicionales
    outputOptions(output, "es_super", suspendWhenHidden = FALSE)

    # Cruces múltiples: «Dos variables» con más de una variable en filas o en columnas (tabla amplia, sin gráfico)
    cr_filas <- reactive(if (identical(input$mode, "two")) fil_())
    cr_columnas <- reactive(if (identical(input$mode, "two")) col_())
    es_cruces <- reactive(identical(input$mode, "two") && (length(cr_filas()) > 1 || length(cr_columnas()) > 1))
    output$es_cruces <- renderText(if (es_cruces()) "si" else "no")
    outputOptions(output, "es_cruces", suspendWhenHidden = FALSE)
    output$sin_grafico <- renderText(if (length(super_vars()) || es_cruces()) "si" else "no")
    outputOptions(output, "sin_grafico", suspendWhenHidden = FALSE)

    # Variables de columna que se ven (las que caben): al principio la primera y, si caben, la segunda; después, las
    # que el usuario marque mientras quepan; las que se añaden a las columnas se ven si caben. Se pueden desmarcar todas,
    # para cambiar una por otra que no cabe con ella.
    cols_prev <- reactiveVal(NULL)
    ncat_cols <- function(vars) stats::setNames(vapply(vars, function(v) cruces_n_categorias(data(), v), 1L), vars)
    observeEvent(list(cr_columnas(), data(), input$nombres), {
      vars <- if (es_cruces()) cr_columnas() else character()
      d <- data()
      vars <- Filter(function(v) valid_choice(d, v), vars)
      niv <- if (length(vars)) ncat_cols(vars) else integer()
      previa <- intersect(vars, cols_prev())
      nuevas <- setdiff(vars, cols_prev())
      sel <- previa
      for (v in nuevas) if (length(previa) && cruces_caben(niv[c(sel, v)])) sel <- c(sel, v)
      if (!length(sel)) sel <- cruces_cols_defecto(niv)
      sel <- vars[vars %in% sel]
      cols_prev(sel)
      ch <- stats::setNames(vars, vapply(vars, choice_label, "", d = d, modo = modo_nombres()))
      updateCheckboxGroupInput(session, "cols_vis", choices = ch, selected = sel, inline = TRUE)
    }, ignoreNULL = FALSE)
    observeEvent(input$cols_vis, {
      if (!es_cruces()) return()
      vars <- cr_columnas()
      sel <- vars[vars %in% input$cols_vis]
      if (!length(sel) || cruces_caben(ncat_cols(sel))) return(cols_prev(sel))
      # no cabe: se vuelve a lo anterior
      showNotification(paste0("En la pantalla caben como mucho ", cruces_max_columnas, " columnas de categorías a la vez. ",
                              "Para cambiar una variable por otra, desmarca antes la primera. ",
                              "El Excel y el CSV llevan todas las variables."), type = "warning")
      updateCheckboxGroupInput(session, "cols_vis", selected = cols_prev())
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    # Tipo de combinación (una categórica, dos numéricas...) para ofrecer solo los gráficos que tienen sentido
    kind <- reactive({
      d <- data()
      req(valid_choice(d, v1_()))
      if (length(super_vars())) "super"
      else if (es_cruces()) { req(valid_choice(d, v2_())); "cruces" }
      else if (input$mode == "two") { req(valid_choice(d, v2_())); chart_kind(d, v1_(), v2_()) }
      else if (input$mode == "three") {
        req(valid_choice(d, v2_()))
        k <- chart_kind(d, v1_(), v2_())
        if (k %in% c("catcat", "numcat")) paste0(k, "3") else k
      }
      else chart_kind(d, v1_())
    })

    observeEvent(input$swap, {
      if (identical(input$mode, "two")) {            # se cambian todas las variables de un lado por las del otro
        f <- input$fs; cc <- input$cs
        req(length(f), length(cc))
        updateSelectizeInput(session, "fs", selected = cc)
        updateSelectizeInput(session, "cs", selected = f)
        return()
      }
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
      en_uso <- c(v1_(), if (input$mode != "one") col_(), if (input$mode == "three") input$v3, super_vars(),
                  if (es_cruces()) c(cr_filas(), cr_columnas()))
      en_uso <- intersect(en_uso, names(d))
      con_ordinal <- length(en_uso) > 0 && any(vapply(d[en_uso], is.ordered, logical(1)))
      tagList(
        if (length(ch)) selectInput(ns("chart"), "Tipo de gráfico", ch,
                                    selected = if (isTRUE(isolate(input$chart) %in% ch)) isolate(input$chart) else ch[1]),
        # el orden por frecuencia solo tiene sentido si hay categorías que ordenar
        if (k %in% c("cat", "mr", "super", "cruces", "catcat", "catcat3", "numcat", "numcat3", "mrcat", "mrmr", "mrnum")) tagList(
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
        if (identical(k, "cruces")) tagList(
          radioButtons(ns("cr_est"), "Qué mostrar en las casillas", stats::setNames(names(cruces_estadisticos), unname(cruces_estadisticos)),
                       selected = isolate(input$cr_est) %||% "pct_col"),
          # pruebas de la vista de % verticales: cada una se puede quitar por separado
          conditionalPanel("input.cr_est == 'pct_col'", ns = ns,
            tags$label(class = "control-label", "Pruebas que se muestran"),
            checkboxInput(ns("cr_chi"), "χ² (F en las numéricas)", value = !isFALSE(isolate(input$cr_chi))),
            checkboxInput(ns("cr_sig"), "Significación (Sig.)", value = !isFALSE(isolate(input$cr_sig)))),
          # asteriscos por casilla: en las vistas de porcentajes; sin ellos, cursiva
          conditionalPanel("input.cr_est != 'n' && input.cr_ast != 'no'", ns = ns,
            checkboxInput(ns("cr_est_ast"), "Significación (***)", value = !isFALSE(isolate(input$cr_est_ast)))),
          conditionalPanel("input.cr_est == 'pct_col'", ns = ns,
            checkboxInput(ns("cr_v"), "V de Cramér (Eta en las numéricas)", value = !isFALSE(isolate(input$cr_v)))),
          # casillas (% o medias) que difieren de una referencia: con asteriscos o en cursiva
          radioButtons(ns("cr_ast"), "Marcar las casillas que difieren", cruces_asteriscos,
                       selected = isolate(input$cr_ast) %||% "resto"),
          conditionalPanel("input.cr_ast != 'no'", ns = ns,
            p(class = "c-hint", style = "margin-top:-8px",
              "*, ** y *** son p < 0,05, 0,01 y 0,001; en naranja por encima de la referencia y en azul por debajo. ",
              "Sin asteriscos, las casillas que difieren van en cursiva."),
            p(class = "c-hint", style = "margin-top:-8px",
              "Sin ponderar, «con el resto» son los residuos ajustados de Haberman y marca las mismas casillas en todas las ",
              "vistas. Con el total, los % verticales se comparan con la columna Total y los horizontales con el % de casos de ",
              "cada columna; «sobre el total» usa siempre Haberman y en las frecuencias no se marca.")),
          conditionalPanel("input.weight != ''", ns = ns,
            radioButtons(ns("cr_pond"), "Datos", c("Ponderados" = "si", "Sin ponderar" = "no"), inline = TRUE,
                         selected = isolate(input$cr_pond) %||% "si")),
          p(class = "c-hint", style = "margin-top:-8px",
            "Con varias variables a la vez no hay gráfico. Usa los botones de arriba de la tabla para elegir qué variables de columna se ven.")),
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
      if (input$mode != "one") req(valid_choice(d, v2_()))
      if (input$mode == "three") req(input$v3 %in% names(d))
      tryCatch({
        sp <- explore_spec()
        explore_from_spec(d, sp, cubo = if (length(sp$filas) > 1 || length(sp$columnas) > 1) cubo_de(d, sp))
      }, error = function(e) list(error = error_es(e)))
    })

    # El cálculo de un cruce múltiple se guarda mientras no cambien las variables, los datos ni las opciones que lo afectan:
    # cambiar de estadístico o de columnas visibles no lo repite.
    cubo_cache <- new.env()
    cubo_de <- function(d, sp) {
      clave <- list(d, sp$filas, sp$columnas, sp$weight, sp$orden, sp$finales, sp$ordinales, sp$nombres)
      if (!identical(clave, cubo_cache$clave)) {
        cubo_cache$cubo <- cruces_cubo_de_spec(d, sp)
        cubo_cache$clave <- clave
      }
      cubo_cache$cubo
    }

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
      if ((length(super_vars()) || es_cruces()) && is.null(r$error)) div(tags$h2(r$title), div(class = "small-2", r$subtitle))
      else tags$h2("Tabla")
    })

    output$table <- renderUI({
      r <- result()
      req(is.null(r$error))
      if (isTRUE(r$kind %in% c("super", "cruces"))) {     # muchos resultados no llevan `kind`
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
      list(mode = input$mode, v1 = v1_(), v2 = if (input$mode != "one") v2_(), nombres = modo_nombres(),
           v3 = if (input$mode == "three") input$v3, vars = sv,
           perdidos = if (length(sv)) !isFALSE(input$perdidos), totales = if (length(sv)) isTRUE(input$totales),
           listwise = if (length(sv)) isTRUE(input$listwise),
           filas = if (es_cruces()) cr_filas(), columnas = if (es_cruces()) cr_columnas(),
           estadistico = if (es_cruces()) input$cr_est %||% "pct_col", cols = if (es_cruces()) cols_prev(),
           ponderado = if (es_cruces()) !identical(input$cr_pond, "no"),
           asteriscos = if (es_cruces()) input$cr_ast %||% "resto",
           simbolos = if (es_cruces()) if (!isFALSE(input$cr_est_ast)) cruces_vistas_ast else character(),   # character(0): en cursiva
           mostrar = if (es_cruces()) as.character(c(if (!isFALSE(input$cr_chi)) "chi", if (!isFALSE(input$cr_sig)) "sig", if (!isFALSE(input$cr_v)) "v")),   # character(0): ninguna
           weight = if (nzchar(input$weight %||% "")) input$weight, pct = input$pct %||% "col",
           chart = input$chart, counts = isTRUE(input$counts), orden = input$orden %||% "original",
           finales = !isFALSE(input$finales), ordinales = isTRUE(input$ordinales))
    }

    add_result <- function(kind) {
      if (!ctx$can_edit()) return(showNotification("Proyecto de solo lectura.", type = "error"))
      r <- result()
      if (!is.null(r$error)) return()
      if (es_cruces() && !length(cols_prev())) return(showNotification("Marca antes una variable de columna.", type = "warning"))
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
        plana <- if (identical(r$kind, "cruces")) {          # todas las variables de columna, con «Variable: categoría» en la cabecera
          sp <- explore_spec()
          cruces_plana(r$cubo, sp$estadistico %||% "pct_col", !isFALSE(sp$ponderado), mostrar = sp$mostrar,
                       asteriscos = sp$asteriscos %||% "resto", simbolos = sp$simbolos)
        } else r$plana %||% r$table
        utils::write.csv(plana, file, row.names = FALSE, fileEncoding = "UTF-8")
      }
    )
    output$dl_xlsx <- downloadHandler(
      filename = function() paste0(safe_filename(result()$title), ".xlsx"),
      content = function(file) {
        r <- result()
        if (identical(r$kind, "cruces")) {
          sp <- explore_spec()
          return(export_cruces_xlsx(r$cubo, file, mostrar = sp$mostrar, asteriscos = sp$asteriscos %||% "resto",
                                    simbolos = sp$simbolos))
        }
        if (!identical(r$kind, "super")) stop("Solo la tabla de varias variables se descarga en Excel.")
        export_super_xlsx(r, file)
      }
    )
  })
}

# Variables que añade un grupo a un selector de Explorar: las del grupo que se ofrecen (categóricas y numéricas; solo
# categóricas con `solo_cat`) y sus conjuntos de respuesta múltiple (los metidos en el grupo y los formados solo por
# variables suyas), en el orden del grupo (los segundos, antes de la primera de sus variables). `opciones`: las claves
# que ofrece el selector, con «mr:» en los conjuntos.
explorar_grupo_claves <- function(d, grupo, opciones, solo_cat = FALSE) {
  gv <- vgroup_vars(d, grupo)
  tipos <- if (solo_cat) categorical_vars(d) else c(categorical_vars(d), numeric_vars(d))
  vars <- intersect(shown_vars(d, gv), tipos)
  sets <- Filter(function(s) vg_tiene_set(gv, s), mr_shown_sets(d))
  claves <- c(vars, if (length(sets)) paste0("mr:", names(sets)))
  pos <- c(match(vars, gv), vapply(names(sets), function(n) {
    i <- match(paste0("mr:", n), gv)
    if (is.na(i)) min(match(sets[[n]]$vars, gv)) - 0.5 else i
  }, numeric(1)))
  claves <- claves[order(pos)]
  claves[claves %in% opciones]
}
