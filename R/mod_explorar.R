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
      div(tags$h1(t_("Tablas")),
          div(class = "text-2", c2(t_("Elige las variables: caring2 propone el gráfico, la tabla y la prueba adecuados.")))),
      seg_radio(ns("mode"), label = t_("Número de dimensiones"), t_n(explorar_modos), selected = "one")
    ),
    div(class = "row g-4",
      div(class = "col-lg-3",
        div(class = "c-card c-card-pad",
          # Una variable: una sola se explora como siempre; con varias, una tabla conjunta (sin gráfico)
          conditionalPanel("input.mode == 'one'", ns = ns,
            selector_ordenado(ns("vs"), t_("Variable o variables"), t_("Una, o varias para una tabla conjunta")),
            uiOutput(ns("vs_grp_ui"))),
          # Dos y tres variables: un selector por lado, con una o varias variables; con varias en algún lado (y siempre
          # con tres), tabla amplia
          conditionalPanel("input.mode != 'one'", ns = ns,
            selector_ordenado(ns("fs"), t_("Variables en filas"), t_("Una, o varias para una tabla amplia")),
            uiOutput(ns("fs_grp_ui")),
            selector_ordenado(ns("cs"), t_("Variables en columnas"), t_("Una, o varias para una tabla amplia")),
            uiOutput(ns("cs_grp_ui")),
            actionButton(ns("swap"), HTML(t_("&#8646; Intercambiar filas y columnas")), class = "btn-light-c w-100 mb-3")),
          conditionalPanel("input.mode == 'three'", ns = ns,
            selectInput(ns("v3"), t_("Variable de control (abarca a las columnas)"), choices = NULL)),
          uiOutput(ns("options")),
          selectInput(ns("weight"), t_("Ponderar por"), choices = t_n(c("Sin ponderar" = ""))),
          selectInput(ns("nombres"), t_("Nombres de las variables"), choices = t_n(nombres_choices), selected = "etiqueta"))
      ),
      div(class = "col-lg-9",
        # con varias variables a la vez (tabla conjunta o amplia) no hay gráfico
        conditionalPanel("output.sin_grafico != 'si'", ns = ns,
          div(class = "c-card c-card-pad mb-4",
            div(class = "d-flex flex-wrap justify-content-between align-items-start gap-2 mb-2",
              div(tags$h2(textOutput(ns("title"), inline = TRUE)),
                  div(class = "small-2", textOutput(ns("subtitle"), inline = TRUE))),
              div(class = "d-flex gap-2 align-items-center flex-wrap",
                div(class = "c-seg c-seg-sm", radioButtons(ns("view_mode"), t_("Tipo de gráfico"), inline = TRUE,
                  t_n(c("Interactivo" = "interactivo", "Estático" = "estatico")), selected = "interactivo")),
                actionButton(ns("about"), t_("Sobre tus datos"), class = "btn-light-c c-about-btn"),
                downloadButton(ns("dl_png"), "PNG", class = "btn-light-c", icon = NULL),
                downloadButton(ns("dl_html"), t_("HTML interactivo"), class = "btn-light-c", icon = NULL),
                actionButton(ns("show_code_plot"), t_("Código R"), class = "btn-light-c"),
                actionButton(ns("add_plot"), t_("+ Añadir al informe"), class = "btn-primary"))),
            div(role = "figure", `aria-labelledby` = ns("title"), `aria-describedby` = ns("chart_desc"),
              conditionalPanel("input.view_mode == 'estatico'", ns = ns, plotOutput(ns("plot"), height = "460px")),
              conditionalPanel("input.view_mode != 'estatico'", ns = ns, plotly::plotlyOutput(ns("plotly"), height = "460px")),
              p(id = ns("chart_desc"), class = "visually-hidden",
                t_("Los mismos datos del gráfico están en la tabla de abajo. «Sobre tus datos» explica cómo leerlo."))))),
        div(class = "c-card c-card-pad",
          div(class = "d-flex flex-wrap justify-content-between align-items-center gap-2 mb-2",
            uiOutput(ns("tabla_head")),
            div(class = "d-flex gap-2 flex-wrap",
              # sin gráfico no está su tarjeta, que es la que lleva «Sobre tus datos»: va con los botones de la tabla
              conditionalPanel("output.sin_grafico == 'si'", ns = ns,
                actionButton(ns("about_tabla"), t_("Sobre tus datos"), class = "btn-light-c c-about-btn")),
              actionButton(ns("show_code"), t_("Código R"), class = "btn-light-c"),
              downloadButton(ns("dl_csv"), "CSV", class = "btn-light-c", icon = NULL),
              conditionalPanel("output.es_super == 'si' || output.es_cruces == 'si'", ns = ns,
                downloadButton(ns("dl_xlsx"), "Excel", class = "btn-light-c", icon = NULL)),
              actionButton(ns("add_table"), t_("+ Añadir al informe"), class = "btn-light-c"))),
          # tabla amplia: qué variables de columna se ven (las que caben en la pantalla; el Excel y el CSV las llevan todas)
          conditionalPanel("output.elegir_cols == 'si'", ns = ns,
            div(class = "c-seg mb-3", checkboxGroupInput(ns("cols_vis"), t_("Variables de columna que se muestran"), choices = NULL, inline = TRUE))),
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

    # La primera variable de cada lado, para no perderla al cambiar de modo (en «Una variable» no hay columnas)
    primera <- reactiveVal(NULL)
    primera_col <- reactiveVal(NULL)

    observeEvent(list(data(), input$mode, input$nombres), {
      d <- data()
      ch <- var_choices(d)
      vars_only <- ch[!startsWith(ch, "mr:")]
      modo <- input$mode %||% "one"
      v1 <- isolate(primera()); v2 <- isolate(primera_col())
      if (!isTRUE(v1 %in% ch)) v1 <- unname(vars_only[min(2, length(vars_only))])
      if (!isTRUE(v2 %in% ch)) v2 <- unname(vars_only[min(3, length(vars_only))])
      sel_vs <- intersect(input$vs, unname(ch))
      if (modo != "one" || !length(sel_vs)) sel_vs <- unique(c(v1, sel_vs[-1]))
      updateSelectizeInput(session, "vs", choices = ch, selected = sel_vs)
      sel_fs <- unique(c(v1, intersect(input$fs, unname(ch))[-1]))
      sel_cs <- intersect(input$cs, unname(ch))
      if (!length(sel_cs)) sel_cs <- v2
      updateSelectizeInput(session, "fs", choices = ch, selected = sel_fs)
      updateSelectizeInput(session, "cs", choices = ch, selected = sel_cs)
      primera(v1); primera_col(sel_cs[1])
      # variable de control: una categórica que no esté ya en las filas ni en las columnas
      sin_mr <- var_choices(d, mr = FALSE)
      cats <- sin_mr[sin_mr %in% categorical_vars(d)]
      libres <- cats[!cats %in% c(sel_fs, sel_cs)]
      keep3 <- if (isTRUE(input$v3 %in% cats) && (input$v3 %in% libres || modo != "three")) input$v3
               else unname(c(libres, cats)[min(1, length(cats))])
      updateSelectInput(session, "v3", choices = cats, selected = keep3)
      nums <- numeric_vars(d)
      wsel <- if (isTRUE(input$weight %in% nums)) input$weight else ""
      updateSelectInput(session, "weight", choices = c(stats::setNames("", t_("Sin ponderar")), nums), selected = wsel)
    })

    # Las listas de los tres modos comparten la primera variable. La sincronización va siempre en UN SOLO sentido, desde
    # los selectores del modo que se está usando hacia los otros: si fuera en los dos, la copia que vuelve con retraso
    # (mientras se calcula la tabla) reescribiría lo que el usuario acaba de elegir.
    observeEvent(input$vs, {
      if (identical(input$mode, "one") && length(input$vs) && valid_choice(data(), input$vs[1])) primera(input$vs[1])
    }, ignoreNULL = TRUE)
    observeEvent(input$fs, {
      if (identical(input$mode, "one") || !valid_choice(data(), input$fs[1])) return()
      primera(input$fs[1])
      if (!identical(input$vs[1], input$fs[1])) updateSelectizeInput(session, "vs", selected = unique(c(input$fs[1], input$vs[-1])))
    }, ignoreNULL = TRUE)
    observeEvent(input$cs, {
      if (!identical(input$mode, "one") && valid_choice(data(), input$cs[1])) primera_col(input$cs[1])
    }, ignoreNULL = TRUE)

    # Al elegir un grupo en el desplegable de un selector, se añaden a ese selector sus variables (y los conjuntos
    # formados solo por variables suyas). En columnas solo sirven las categóricas y los conjuntos. Las variables del
    # grupo quedan juntas y en su orden, detrás de las demás (también las suyas que ya estuvieran elegidas).
    anadir_grupo <- function(adder, target, solo_cat = FALSE) {
      observeEvent(input[[adder]], {
        g <- input[[adder]]
        req(nzchar(g))
        claves <- explorar_grupo_claves(data(), g, unname(var_choices(data())), solo_cat)
        # la variable de control no puede estar además en las filas o en las columnas
        if (identical(input$mode, "three") && target != "vs") claves <- setdiff(claves, input$v3)
        updateSelectizeInput(session, target, selected = c(setdiff(input[[target]], claves), claves))
        updateSelectInput(session, adder, selected = "")
        if (!length(claves)) showNotification(t_("Ninguna variable de ese grupo sirve aquí."), type = "warning")
      }, ignoreInit = TRUE)
    }
    anadir_grupo("vs_grp", "vs")
    anadir_grupo("fs_grp", "fs")
    anadir_grupo("cs_grp", "cs", solo_cat = TRUE)

    # Variables de cada lado: la de la lista en «Una variable»; las de los dos selectores múltiples en los otros modos
    valid_vars <- function(x) as.character(unique(Filter(function(v) valid_choice(data(), v), x)))
    fil_ <- reactive(if (identical(input$mode %||% "one", "one")) input$vs[1] else valid_vars(input$fs))
    col_ <- reactive(if (!identical(input$mode %||% "one", "one")) valid_vars(input$cs))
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

    # Tabla amplia: «Dos variables» con más de una variable en filas o en columnas, y «Tres variables» siempre
    es_cruces <- reactive(switch(input$mode %||% "one", one = FALSE,
      two = length(fil_()) > 1 || length(col_()) > 1,
      three = length(fil_()) > 0 && length(col_()) > 0))
    # las de la tabla: en «Tres variables», con una a cada lado, la numérica pasa a las filas
    lados <- reactive({
      if (!identical(input$mode, "three")) list(filas = fil_(), columnas = col_())
      else cruces_lados(data(), fil_(), col_())
    })
    cr_filas <- reactive(if (es_cruces()) lados()$filas)
    cr_columnas <- reactive(if (es_cruces()) lados()$columnas)
    hay_grafico3 <- reactive(identical(input$mode, "three") && es_cruces() && cruces_con_grafico(data(), fil_(), col_()))
    output$es_cruces <- renderText(if (es_cruces()) "si" else "no")
    outputOptions(output, "es_cruces", suspendWhenHidden = FALSE)
    output$sin_grafico <- renderText(if (length(super_vars()) || (es_cruces() && !hay_grafico3())) "si" else "no")
    outputOptions(output, "sin_grafico", suspendWhenHidden = FALSE)
    # elegir las variables de columna que se ven solo tiene sentido si hay más de una variable a algún lado
    output$elegir_cols <- renderText(if (es_cruces() && (length(fil_()) > 1 || length(col_()) > 1)) "si" else "no")
    outputOptions(output, "elegir_cols", suspendWhenHidden = FALSE)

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
      showNotification(paste0(t_("En la pantalla caben como mucho %s columnas de categorías a la vez. ", cruces_max_columnas),
                              t_("Para cambiar una variable por otra, desmarca antes la primera. "),
                              t_("El Excel y el CSV llevan todas las variables.")), type = "warning")
      updateCheckboxGroupInput(session, "cols_vis", selected = cols_prev())
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    # Tipo de combinación (una categórica, dos numéricas...) para ofrecer solo los gráficos que tienen sentido
    kind <- reactive({
      d <- data()
      req(valid_choice(d, v1_()))
      if (length(super_vars())) "super"
      else if (es_cruces()) "cruces"
      else if (input$mode == "two") { req(valid_choice(d, v2_())); chart_kind(d, v1_(), v2_()) }
      else if (input$mode == "three") req(FALSE)          # sin variables en filas o en columnas no hay nada
      else chart_kind(d, v1_())
    })

    observeEvent(input$swap, {              # se cambian todas las variables de un lado por las del otro
      f <- input$fs; cc <- input$cs
      req(length(f), length(cc))
      updateSelectizeInput(session, "fs", selected = cc)
      updateSelectizeInput(session, "cs", selected = f)
    })

    # Marcar las casillas que difieren: con qué se comparan y, si se marcan, con asteriscos o en cursiva
    casilla_ast <- function(cuando) conditionalPanel(cuando, ns = ns,
      checkboxInput(ns("cr_est_ast"), t_("Significación (***)"), value = !isFALSE(isolate(input$cr_est_ast))))
    radio_ast <- function(opciones = cruces_asteriscos) radioButtons(ns("cr_ast"), t_("Marcar las casillas que difieren"), t_n(opciones),
                                                                     selected = isolate(input$cr_ast) %||% "resto")

    output$options <- renderUI({
      k <- kind()
      # con tres variables y una sola a cada lado, el gráfico por paneles que acompaña a la tabla
      ch <- chart_choices(if (hay_grafico3()) paste0(chart_kind(data(), v1_(), v2_()), "3") else k)
      # ¿alguna de las variables elegidas es ordinal? Entonces se ofrece incluirlas en el orden
      d <- data()
      en_uso <- c(v1_(), col_(), if (input$mode == "three") input$v3, super_vars(), if (es_cruces()) c(cr_filas(), cr_columnas()))
      en_uso <- intersect(en_uso, names(d))
      con_ordinal <- length(en_uso) > 0 && any(vapply(d[en_uso], is.ordered, logical(1)))
      tagList(
        if (length(ch)) selectInput(ns("chart"), t_("Tipo de gráfico"), t_n(ch),
                                    selected = if (isTRUE(isolate(input$chart) %in% ch)) isolate(input$chart) else ch[1]),
        # intervalos de confianza: en las barras (con tres variables, las del gráfico que acompaña a la tabla)
        if (k %in% c("cat", "mr", "catcat", "mrcat", "mrmr") || (hay_grafico3() && chart_kind(data(), v1_(), v2_()) == "catcat"))
          conditionalPanel("['barras_h', 'barras_v', 'puntos', 'agrupadas'].indexOf(input.chart) > -1", ns = ns,
            checkboxInput(ns("ic"), t_("Intervalos de confianza (95%) en las barras"), value = isTRUE(isolate(input$ic)))),
        # el orden por frecuencia solo tiene sentido si hay categorías que ordenar
        if (k %in% c("cat", "mr", "super", "cruces", "catcat", "numcat", "mrcat", "mrmr", "mrnum")) tagList(
          selectInput(ns("orden"), t_("Orden de las categorías"), t_n(orden_choices),
                      selected = isolate(input$orden) %||% "original"),
          conditionalPanel("input.orden == 'desc' || input.orden == 'asc'", ns = ns,
            checkboxInput(ns("finales"), t_("Dejar al final «NS/NC», «Otros» y similares"),
                          value = !isFALSE(isolate(input$finales))),
            if (con_ordinal) checkboxInput(ns("ordinales"), t_("Incluir también las variables ordinales"),
                                           value = isTRUE(isolate(input$ordinales)))),
          p(class = "c-hint", style = "margin-top:-8px",
            t_("Solo cambia la vista; los datos no se tocan. "),
            if (con_ordinal) t_("Las variables ordinales conservan el orden de su escala salvo que marques la casilla.")
            else t_("Las variables ordinales conservan siempre el orden de su escala."))),
        if (identical(k, "super")) tagList(
          checkboxInput(ns("perdidos"), t_("Mostrar la fila de perdidos de cada variable"),
                        value = !isFALSE(isolate(input$perdidos))),
          checkboxInput(ns("totales"), t_("Mostrar el total de cada variable"), value = isTRUE(isolate(input$totales))),
          checkboxInput(ns("listwise"), t_("Usar solo los casos con datos en todas las variables"),
                        value = isTRUE(isolate(input$listwise))),
          p(class = "c-hint", style = "margin-top:-8px",
            t_("Con esta casilla todas las variables se calculan sobre los mismos casos (los que no tienen ningún dato perdido) y no hay filas de perdidos."))),
        if (identical(k, "cruces")) tagList(
          if (identical(input$mode, "three")) tagList(
            radioButtons(ns("cr_todos"), t_("Bloque «Todos» (sin la variable de control)"),
                         t_n(c("No" = "no", "A la izquierda" = "izq", "A la derecha" = "der")), inline = TRUE,
                         selected = isolate(input$cr_todos) %||% "no"),
            conditionalPanel("input.cr_todos != 'no'", ns = ns,
              checkboxInput(ns("cr_medio"), t_("Sumar 0,5 a las casillas vacías antes de la prueba de interacción"),
                            value = isTRUE(isolate(input$cr_medio))))),
          radioButtons(ns("cr_est"), t_("Qué mostrar en las casillas"), stats::setNames(names(cruces_estadisticos), t_(unname(cruces_estadisticos))),
                       selected = isolate(input$cr_est) %||% "pct_col"),
          # pruebas de la vista de % verticales: cada una se puede quitar por separado
          conditionalPanel("input.cr_est == 'pct_col'", ns = ns,
            tags$label(class = "control-label", t_("Pruebas que se muestran")),
            checkboxInput(ns("cr_chi"), t_("χ² (F en las numéricas)"), value = !isFALSE(isolate(input$cr_chi))),
            checkboxInput(ns("cr_sig"), t_("Significación (Sig.)"), value = !isFALSE(isolate(input$cr_sig)))),
          # asteriscos por casilla: en las vistas de porcentajes; sin ellos, cursiva
          casilla_ast("input.cr_est != 'n' && input.cr_ast != 'no'"),
          conditionalPanel("input.cr_est == 'pct_col'", ns = ns,
            checkboxInput(ns("cr_v"), t_("V de Cramér (Eta en las numéricas)"), value = !isFALSE(isolate(input$cr_v)))),
          # casillas (% o medias) que difieren de una referencia: con asteriscos o en cursiva
          radio_ast(),
          conditionalPanel("input.weight != ''", ns = ns,
            radioButtons(ns("cr_pond"), t_("Datos"), t_n(c("Ponderados" = "si", "Sin ponderar" = "no")), inline = TRUE,
                         selected = isolate(input$cr_pond) %||% "si")),
          # las explicaciones largas, plegadas para que el panel no se llene de texto
          ayuda_detalle("¿Cómo se lee?",
            if (identical(input$mode, "three")) tagList(
              p(t_("Porcentajes y pruebas se calculan dentro de cada categoría de control. Si no caben todas las columnas en la "),
                t_("pantalla, hay una pestaña por categoría. El gráfico solo sale con una variable en filas y otra en columnas.")),
              p(t_("En el bloque «Todos» las pruebas son de interacción (†): si la relación entre filas y columnas es igual en "),
                t_("todas las categorías de control.")))
            else p(t_("Con varias variables a la vez no hay gráfico. Usa los botones de arriba de la tabla para elegir qué "),
                   t_("variables de columna se ven.")),
            conditionalPanel("input.cr_ast != 'no'", ns = ns,
              p(t_("*, ** y *** son p < 0,05, 0,01 y 0,001; en naranja por encima de la referencia y en azul por debajo. "),
                t_("Sin asteriscos, las casillas que difieren van en cursiva.")),
              p(t_("Sin ponderar, «con el resto» son los residuos ajustados de Haberman y marca las mismas casillas en todas las "),
                t_("vistas. Con el total, los % verticales se comparan con la columna Total y los horizontales con el % de casos de "),
                t_("cada columna; «sobre el total» usa siempre Haberman y en las frecuencias no se marca."))))),
        if (k %in% c("mrcat", "mrmr")) checkboxInput(ns("counts"), t_("Mostrar también los recuentos (n) en la tabla"), value = isTRUE(isolate(input$counts))),
        if (identical(k, "catcat")) tagList(
          radioButtons(ns("pct"), t_("Porcentajes"),
            t_n(c("Verticales (cada columna suma 100%)" = "col", "Horizontales (cada fila suma 100%)" = "row",
              "Sobre el total" = "total")),
            selected = isolate(input$pct) %||% "col"),
          checkboxInput(ns("counts"), t_("Mostrar también los recuentos (n) en la tabla"), value = isTRUE(isolate(input$counts)))),
        # una variable a cada lado: las mismas marcas que en las tablas amplias
        if (k %in% c("catcat", "numcat", "mrmr", "mrcat", "mrnum")) tagList(
          radio_ast(switch(k,
            numcat = stats::setNames(cruces_asteriscos, c("Con el resto de los grupos", "Con el total", "No marcar")),
            mrnum = stats::setNames(cruces_asteriscos, c("Con quienes no la marcan", "Con el total", "No marcar")),
            cruces_asteriscos)),
          casilla_ast("input.cr_ast != 'no'")))
    })

    result <- reactive({
      d <- data()
      req(valid_choice(d, v1_()))
      if (input$mode != "one") req(valid_choice(d, v2_()))
      if (input$mode == "three") req(input$v3 %in% names(d))
      tryCatch({
        sp <- explore_spec()
        explore_from_spec(d, sp, cubo = if (es_cruces()) cubo_de(d, sp))
      }, error = function(e) list(error = error_es(e)))
    })

    # El cálculo de un cruce múltiple se guarda mientras no cambien las variables, los datos ni las opciones que lo afectan:
    # cambiar de estadístico o de columnas visibles no lo repite.
    cubo_cache <- new.env()
    cubo_de <- function(d, sp) {
      clave <- list(d, sp$mode, sp$filas, sp$columnas, sp$v3, sp$weight, sp$orden, sp$finales, sp$ordinales, sp$nombres, sp$medio)
      if (!identical(clave, cubo_cache$clave)) {
        cubo_cache$cubo <- cruces_cubo_de_spec(d, sp)
        cubo_cache$clave <- clave
      }
      cubo_cache$cubo
    }

    todos_ <- function() if (isTRUE(input$cr_todos %in% c("izq", "der"))) input$cr_todos else "no"

    output$title <- renderText({ r <- result(); r$title %||% "" })
    output$subtitle <- renderText({ r <- result(); r$subtitle %||% "" })

    output$plot <- renderPlot({
      r <- result()
      validate(need(is.null(r$error), r$error))
      validate(need(!is.null(r$plot), t_("Esta variable no tiene gráfico.")))
      r$plot
    }, res = 110, alt = function() {
      r <- result()
      paste0(t_("Gráfico: "), r$title %||% "", t_(". Los datos están en la tabla de abajo."))
    })

    # «Sobre tus datos»: el botón de la tarjeta del gráfico o, sin gráfico, el de la tabla
    explicar <- function() about_modal(tryCatch(explain_explore(data(), explore_spec(), result()),
                                                error = function(e) p(t_("No se ha podido preparar la explicación: "), error_es(e))))
    observeEvent(input$about, explicar())
    observeEvent(input$about_tabla, explicar())

    output$plotly <- plotly::renderPlotly({
      req(!identical(input$view_mode, "estatico"))
      r <- result()
      validate(need(is.null(r$error), r$error))
      validate(need(!is.null(r$plot), t_("Esta variable no tiene gráfico.")))
      to_plotly(r)
    })

    output$dl_html <- downloadHandler(
      filename = function() paste0(safe_filename(result()$title), ".html"),
      content = function(file) {
        r <- result()
        if (is.null(r$plot)) stop(t_("Este resultado no tiene gráfico."))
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
      if ((length(super_vars()) || (es_cruces() && !hay_grafico3())) && is.null(r$error)) div(tags$h2(r$title), div(class = "small-2", r$subtitle))
      else tags$h2(t_("Tabla"))
    })

    output$table <- renderUI({
      r <- result()
      req(is.null(r$error))
      if (isTRUE(r$kind %in% c("super", "cruces"))) {     # muchos resultados no llevan `kind`
        sp <- explore_spec()
        cols <- if (es_cruces()) cols_prev()
        # con variable de control, si no caben todos los bloques juntos, una pestaña por cada uno
        if (es_cruces() && cruces_en_pestanas(r$cubo, cols, todos_())) return(pestanas_ui(r, sp))
        return(div(style = "overflow-x:auto", html_table(r$table)))
      }
      dir_note <- if (input$mode == "two" && identical(kind(), "mrcat")) {
        t_("↓ % de casos de cada grupo: las columnas suman más de 100% porque se puede marcar más de una opción.")
      } else if (input$mode == "two" && identical(kind(), "mrmr")) {
        t_("→ % de los casos que marcan la opción de cada fila: las filas suman más de 100% porque se puede marcar más de una opción.")
      } else if (input$mode == "two" && identical(kind(), "catcat")) {
        switch(input$pct %||% "col",
          col = t_("↓ Porcentajes verticales: cada columna suma 100% (fila Total)."),
          row = t_("→ Porcentajes horizontales: cada fila suma 100% (columna Total)."),
          t_("Porcentajes sobre el total: todas las casillas juntas suman 100%."))
      }
      tagList(
        if (!is.null(dir_note)) div(class = "c-dir-note", dir_note),
        div(style = "overflow-x:auto", html_table(r$table, total_last = identical(r$table[[1]][nrow(r$table)], "Total"))))
    })

    # Las pestañas de la tabla con variable de control: cada una es la tabla de dos variables de sus casos
    pestanas_ui <- function(r, sp) {
      v <- cruces_pestanas(r$cubo, todos_())
      paneles <- lapply(seq_along(v), function(i) {
        tab <- cruces_tabla(cruces_bloque(r$cubo, v[[i]]), sp$estadistico %||% "pct_col", !isFALSE(sp$ponderado), sp$cols,
                            mostrar = sp$mostrar, asteriscos = sp$asteriscos %||% "resto", simbolos = sp$simbolos)
        bslib::nav_panel(names(v)[i], value = v[[i]], div(style = "overflow-x:auto", class = "mt-2", html_table(tab)))
      })
      sel <- isolate(input$cr_tab)
      tagList(
        div(class = "small-2 mb-1", paste0(t_("Variable de control: "), r$cubo$control$label)),
        do.call(bslib::navset_underline, c(list(id = ns("cr_tab"), selected = if (isTRUE(sel %in% v)) sel else v[[1]]), paneles)))
    }

    explore_spec <- function() {
      sv <- super_vars()
      list(mode = input$mode, v1 = v1_(), v2 = if (input$mode != "one") v2_(), nombres = modo_nombres(),
           v3 = if (input$mode == "three") input$v3, vars = sv,
           perdidos = if (length(sv)) !isFALSE(input$perdidos), totales = if (length(sv)) isTRUE(input$totales),
           listwise = if (length(sv)) isTRUE(input$listwise),
           filas = if (es_cruces()) fil_(), columnas = if (es_cruces()) col_(),     # las elegidas, sin intercambiar
           todos = if (input$mode == "three") todos_(), medio = if (input$mode == "three") isTRUE(input$cr_medio),
           estadistico = if (es_cruces()) input$cr_est %||% "pct_col", cols = if (es_cruces()) cols_prev(),
           ponderado = if (es_cruces()) !identical(input$cr_pond, "no"),
           asteriscos = if (es_cruces() || input$mode == "two") input$cr_ast %||% "resto",
           simbolos = if (es_cruces() || input$mode == "two") if (!isFALSE(input$cr_est_ast)) cruces_vistas_ast else character(),   # character(0): en cursiva
           mostrar = if (es_cruces()) as.character(c(if (!isFALSE(input$cr_chi)) "chi", if (!isFALSE(input$cr_sig)) "sig", if (!isFALSE(input$cr_v)) "v")),   # character(0): ninguna
           weight = if (nzchar(input$weight %||% "")) input$weight, pct = input$pct %||% "col",
           chart = input$chart, ic = isTRUE(input$ic), counts = isTRUE(input$counts), orden = input$orden %||% "original",
           finales = !isFALSE(input$finales), ordinales = isTRUE(input$ordinales))
    }

    # «Código R» de la tabla que se ve (con la tabla en pestañas, la de la pestaña abierta)
    observeEvent(input$show_code, {
      r <- result()
      req(is.null(r$error))
      sp <- explore_spec()
      if (es_cruces() && cruces_en_pestanas(r$cubo, sp$cols, sp$todos %||% "no")) {
        v <- cruces_pestanas(r$cubo, sp$todos %||% "no")
        sp$pestana <- if (isTRUE(input$cr_tab %in% v)) input$cr_tab else v[[1]]
      }
      showModal(modal_codigo(session$ns, t_("Código R de esta tabla"),
        t_("Para reproducirla, ejecuta primero el script de preparación de datos (botón «Código R» de la barra del proyecto)."),
        caring = codigo_caring(data(), sp, "tabla"), nativo = codigo_tabla(data(), sp)))
    })

    # «Código R» del gráfico que se ve
    observeEvent(input$show_code_plot, {
      r <- result()
      req(is.null(r$error))
      sp <- explore_spec()
      codigo <- codigo_grafico(data(), sp)
      if (is.null(codigo)) return(showNotification(t_("Este resultado no tiene gráfico."), type = "warning"))
      showModal(modal_codigo(session$ns, t_("Código R de este gráfico"),
        t_("La versión nativa dibuja el gráfico con ggplot2. Ejecuta primero el script de preparación de datos (botón «Código R» de la barra del proyecto)."),
        caring = codigo_caring(data(), sp, "grafico"), nativo = codigo))
    })

    add_result <- function(kind) {
      if (!ctx$can_edit()) return(showNotification(t_("Proyecto de solo lectura."), type = "error"))
      r <- result()
      if (!is.null(r$error)) return()
      if (kind == "tabla" && es_cruces() && !length(cols_prev())) {
        return(showNotification(t_("Marca antes una variable de columna."), type = "warning"))
      }
      sp <- explore_spec()
      # con la tabla en pestañas se añade solo la que se está viendo
      if (kind == "tabla" && es_cruces() && cruces_en_pestanas(r$cubo, sp$cols, sp$todos %||% "no")) {
        v <- cruces_pestanas(r$cubo, sp$todos %||% "no")
        sp$pestana <- if (isTRUE(input$cr_tab %in% v)) input$cr_tab else v[[1]]
        r <- explore_from_spec(data(), sp, cubo = r$cubo)
      }
      png <- tempfile(fileext = ".png")
      on.exit(unlink(png))
      if (kind == "grafico") {
        if (is.null(r$plot)) return(showNotification(t_("Este resultado no tiene gráfico."), type = "error"))
        save_plot_png(r$plot, png)
      } else {
        save_table_png(r$table, r$title, png)
      }
      # Se guarda la receta del resultado (variables y opciones), no el objeto gráfico:
      # ocupa unos pocos KB y permite volver a dibujarlo (p. ej., con otros colores).
      obj <- list(table = r$table, subtitle = r$subtitle, stats = r$stats, spec = sp)
      # un cruce se guarda con todas las variables de columna: en Informes se elige cuáles enseña cada página
      if (kind == "tabla" && identical(r$kind, "cruces")) {
        obj$spec$completa <- TRUE
        obj$table <- cruces_completa(r, obj$spec)
      }
      # versión interactiva para verlo así en los informes (las descargas usan la imagen)
      if (kind == "grafico") obj$fig <- tryCatch(plotly_figure_json(to_plotly(r)), error = function(e) "")
      foto <- filtro_foto(ctx$proj$original, ctx$proj$recipe, ctx$proj$dir)
      save_result(ctx$proj$dir, kind, r$title, obj, png = png, source = t_("Tablas"), data_hash = recipe_hash(ctx$proj$recipe),
                  filtro = foto$filtro, nota = foto$nota)
      ctx$results_changed()
      if (!avisar_sin_imagen(png, if (kind == "grafico") t_("El gráfico") else t_("La tabla")))
        showNotification(t_(if (kind == "grafico") "Gráfico añadido a los resultados del proyecto. Lo encontrarás en Informes." else "Tabla añadida a los resultados del proyecto. Lo encontrarás en Informes."),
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
                       asteriscos = sp$asteriscos %||% "resto", simbolos = sp$simbolos, todos = sp$todos %||% "no")
        } else r$plana %||% r$table
        utils::write.csv(tabla_traducida(plana), file, row.names = FALSE, fileEncoding = "UTF-8")
      }
    )
    output$dl_xlsx <- downloadHandler(
      filename = function() paste0(safe_filename(result()$title), ".xlsx"),
      content = function(file) {
        r <- result()
        if (identical(r$kind, "cruces")) {
          sp <- explore_spec()
          return(export_cruces_xlsx(r$cubo, file, mostrar = sp$mostrar, asteriscos = sp$asteriscos %||% "resto",
                                    simbolos = sp$simbolos, todos = sp$todos %||% "no"))
        }
        if (!identical(r$kind, "super")) stop(t_("Solo la tabla de varias variables se descarga en Excel."))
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
