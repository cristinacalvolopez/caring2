# Paso 3 · Redes ----------------------------------------------------------------------------

# Qué le falta a un análisis para poder hacerse, según sus argumentos obligatorios (NULL = nada). x son las
# entradas del formulario; solo cuentan las variables que valen para el tipo elegido (al cambiar de análisis
# pueden quedar elegidas las del anterior).
falta_para_analizar <- function(d, tipo, x) {
  cats <- categorical_vars(d); nums <- numeric_vars(d)
  elegidas <- function(v, entre) intersect(as.character(v), entre)
  al_menos <- function(entre) {
    n <- net_types[[tipo]]$min
    if (length(elegidas(x$vars, entre)) < n) t_("Falta: elegir al menos %s variables.", n)
  }
  switch(tipo,
    factorial = al_menos(c(cats, nums)),
    coincidencias = , loglineal = al_menos(cats),
    correlaciones = al_menos(nums),
    multiple = {
      conjuntos <- names(mr_shown_sets(d))
      if (!length(conjuntos)) t_("Falta: un conjunto de respuesta múltiple (se crea en Datos).")
      else if (!length(elegidas(x$vars, paste0("mr:", conjuntos)))) t_("Falta: elegir un conjunto de respuesta múltiple.")
    },
    arbol = , regresion = {
      dep <- elegidas(if (tipo == "arbol") x$a_dep else x$dep, c(cats, nums))
      indep <- setdiff(elegidas(x$vars, c(cats, nums)), dep)
      if (!length(dep) && !length(indep)) t_("Falta: elegir qué quieres explicar y con qué variables.")
      else if (!length(dep)) t_("Falta: elegir la variable que quieres explicar.")
      else if (!length(indep)) t_("Falta: elegir alguna variable explicativa.")
    },
    trayectorias = {
      lineas <- sub("#.*", "", unlist(strsplit(x$model %||% "", "\n")))
      if (!any(nzchar(trimws(lineas)))) t_("Falta: escribir el modelo.")
    },
    evolucion = if (!all(nzchar(c(x$t_name %||% "", x$t_start %||% "", x$t_end %||% "")) %in% TRUE))
      t_("Falta: elegir el nombre, el inicio y el fin."))
}

mod_redes_ui <- function(id) {
  ns <- NS(id)
  types <- names(net_types)
  div(class = "c-main", style = "max-width:1480px",
    div(class = "row g-4",
      div(class = "col-xl-3 col-lg-4",
        div(class = "c-card c-card-pad mb-3 c-analysis",
          tags$h2(t_("¿Qué quieres ver?")),
          selectInput(ns("type"), span(class = "visually-hidden", t_("Tipo de análisis")), selected = "factorial",
            choices = stats::setNames(types, t_(vapply(net_types, function(x) x$titulo, "")))),
          uiOutput(ns("type_desc"))
        ),
        # «Analizar», encima de las opciones y siempre a la vista (ver .c-analizar en caring.css)
        div(class = "c-card c-analizar mb-3", uiOutput(ns("go_ui"))),
        div(class = "c-card c-card-pad",
          uiOutput(ns("var_inputs")),
          uiOutput(ns("main_opts")),
          selectInput(ns("weight"), t_("Ponderar por"), choices = stats::setNames("", t_("Sin ponderar"))),
          uiOutput(ns("graph_opts")),
          bslib::accordion(open = FALSE, class = "mb-3",
            bslib::accordion_panel(t_("Opciones de texto"),
              textInput(ns("title"), t_("Título del gráfico")),
              textInput(ns("note"), t_("Nota al pie")),
              uiOutput(ns("adv_opts"))
            )
          )
        )
      ),
      div(class = "col-xl-9 col-lg-8",
        div(class = "c-card", id = ns("resultado"),
          div(class = "d-flex flex-wrap justify-content-between align-items-center gap-2",
              style = "padding:14px 20px; border-bottom:1px solid #E3E3E3",
            div(tags$h2(style = "font-size:22px", textOutput(ns("net_title"), inline = TRUE)),
                div(class = "small-2", textOutput(ns("net_info"), inline = TRUE))),
            uiOutput(ns("net_actions"))),
          uiOutput(ns("net_view")),
          uiOutput(ns("net_tabla")))
      )
    )
  )
}

mod_redes_server <- function(id, ctx) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    data <- ctx$data
    current <- reactiveValues(html = NULL, net = NULL, spec = NULL, title = NULL, error = NULL)

    labelled_choices <- function(d, vars) {
      vars <- shown_vars(d, vars)                  # las ocultas no se ofrecen
      if (!length(vars)) return(character())
      stats::setNames(vars, vapply(vars, function(v) {
        l <- var_label(d, v); if (l == v) v else paste0(l, " (", v, ")") }, ""))
    }

    observeEvent(data(), {
      nums <- numeric_vars(data())
      updateSelectInput(session, "weight", choices = c(stats::setNames("", t_("Sin ponderar")), nums),
                        selected = if (isTRUE(input$weight %in% nums)) input$weight else "")
    })

    observeEvent(ctx$state$redes_preset, {
      pr <- ctx$state$redes_preset
      req(pr$type %in% names(net_types))
      updateSelectInput(session, "type", selected = pr$type)
      ctx$state$redes_preset <- NULL
    })

    output$type_desc <- renderUI({
      tagList(p(class = "c-hint", style = "margin:-4px 0 0", t_(net_types[[input$type %||% "factorial"]]$desc)),
              net_help_ui(input$type %||% "factorial"))
    })

    group_adder_server(input, session, "vars_grp", "vars", data, function() session$userData$vars_choices)
    group_adder_server(input, session, "passive_grp", "passive", data, function() session$userData$passive_choices)

    output$var_inputs <- renderUI({
      d <- data()
      t <- input$type %||% "factorial"
      cats <- labelled_choices(d, categorical_vars(d))
      nums <- labelled_choices(d, numeric_vars(d))
      txt <- labelled_choices(d, names(d)[vapply(d, is.character, logical(1))])
      prev <- isolate(input$vars)
      session$userData$vars_choices <- NULL
      multi <- function(choices, label, help) {
        session$userData$vars_choices <- choices
        tagList(
          selectizeInput(ns("vars"), label, choices = elegidas_primero(choices, prev), multiple = TRUE,
                         selected = intersect(prev, choices),
                         options = opciones_ordenadas(t_("Elige variables…"))),
          group_adder_ui(ns("vars_grp"), d),
          p(class = "c-hint", style = "margin-top:-8px", help))
      }
      todas <- labelled_choices(d, names(d))
      tiempos <- labelled_choices(d, names(d)[vapply(d, function(x) is.numeric(x) || inherits(x, c("Date", "POSIXct")), logical(1))])
      sel_keep <- function(id, choices, default = NULL) { v <- isolate(input[[id]]); if (isTRUE(v %in% choices)) v else default }
      # primera variable cuyo nombre se parece a alguno de los dados (nombre, inicio, fin, grupo)
      adivina <- function(choices, pat, default) {
        hit <- choices[grepl(pat, choices, ignore.case = TRUE)]
        if (length(hit)) hit[1] else default
      }
      switch(t,
        evolucion = tagList(
          p(class = "c-hint", t_("Cada caso es un periodo: por ejemplo, personas (nacimiento y muerte), cargos, legislaturas o contratos.")),
          selectInput(ns("t_name"), t_("Nombre de cada caso"), todas,
                      selected = sel_keep("t_name", todas, adivina(todas, "^(nombre|name|titulo|caso|persona)", todas[1]))),
          selectInput(ns("t_start"), t_("Inicio (año o fecha)"), tiempos,
                      selected = sel_keep("t_start", tiempos, adivina(tiempos, "nacim|inicio|start|birth|desde|alta", tiempos[1]))),
          selectInput(ns("t_end"), t_("Fin (año o fecha)"), tiempos,
                      selected = sel_keep("t_end", tiempos, adivina(tiempos, "muerte|fallec|fin|end|death|hasta|baja", tiempos[min(2, length(tiempos))]))),
          p(class = "c-hint", style = "margin-top:-8px", t_("Si falta el fin, el periodo llega hasta el último año de los datos.")),
          selectInput(ns("t_group"), t_("Color según (opcional)"), c(stats::setNames("", t_("Ninguno")), cats, txt),
                      selected = sel_keep("t_group", c(cats, txt), adivina(cats, "escuela|grupo|group|tipo|partido|corriente", ""))),
          selectInput(ns("t_info"), t_("Texto al pulsar un caso (opcional)"), c(stats::setNames("", t_("Ninguno")), todas), selected = sel_keep("t_info", todas, ""))),
        trayectorias = tagList(
          textAreaInput(ns("model"), t_("Modelo"), rows = 6, value = isolate(input$model) %||% "",
                        placeholder = "satisfaccion ~ edad + ingresos\nconfianza =~ p1 + p2 + p3"),
          div(class = "c-hint", style = "margin-top:-8px; margin-bottom:10px",
              tags$code("y ~ x1 + x2"), t_(" regresión · "), tags$code("lat =~ a + b + c"), t_(" variable latente · "),
              tags$code("a ~~ b"), t_(" correlación. Usa los nombres de las variables.")),
          tags$details(class = "c-mr-sug mb-3", open = if (!nzchar(isolate(input$model) %||% "")) NA,
            tags$summary(tags$strong(t_("Construir el modelo paso a paso"))),
            div(class = "mt-2",
              tags$strong(class = "small-2", t_("Regresión")),
              selectInput(ns("sb_dep"), t_("Variable explicada"), c(nums, cats)),
              selectizeInput(ns("sb_indep"), t_("Variables explicativas"), c(nums, cats), multiple = TRUE,
                             options = opciones_ordenadas()),
              actionButton(ns("sb_add_reg"), t_("Añadir regresión"), class = "btn-light-c btn-sm mb-3"),
              tags$strong(class = "small-2", t_("Variable latente")),
              textInput(ns("sb_lat"), t_("Nombre"), placeholder = "confianza"),
              selectizeInput(ns("sb_ind"), t_("Indicadores (tres o más)"), c(nums, cats), multiple = TRUE,
                             options = opciones_ordenadas()),
              actionButton(ns("sb_add_lat"), t_("Añadir variable latente"), class = "btn-light-c btn-sm mb-3"),
              tags$strong(class = "small-2", t_("Correlación")),
              div(class = "row g-1",
                div(class = "col-6", selectInput(ns("sb_c1"), NULL, c(nums, cats))),
                div(class = "col-6", selectInput(ns("sb_c2"), NULL, c(nums, cats)))),
              actionButton(ns("sb_add_cor"), t_("Añadir correlación"), class = "btn-light-c btn-sm"))),
          p(class = "c-hint", t_("Las categóricas entran con sus códigos (1, 2, 3…): conviene que sean ordinales o dicotómicas."))),
        coincidencias = multi(cats, t_("Variables"), t_("Categóricas. Cada categoría será un nodo. Las numéricas se pueden agrupar en tramos en Datos.")),
        loglineal = multi(cats, t_("Variables"), t_("Categóricas. Mejor pocas variables (3–6).")),
        correlaciones = multi(nums, t_("Variables"), t_("Numéricas. Cada variable será un nodo.")),
        factorial = {
          todas_vars <- c(cats, nums)
          tagList(
            selectizeInput(ns("vars"), t_("Variables activas"), choices = elegidas_primero(todas_vars, prev), multiple = TRUE,
                           selected = intersect(prev, todas_vars),
                           options = opciones_ordenadas(t_("Categóricas o numéricas…"))),
            { session$userData$vars_choices <- todas_vars; group_adder_ui(ns("vars_grp"), d) },
            p(class = "c-hint", style = "margin-top:-8px",
              t_("Construyen los ejes. Pueden ser categóricas (correspondencias), numéricas (componentes principales) o de los dos tipos (análisis de datos mixtos).")),
            selectizeInput(ns("passive"), t_("Variables pasivas (opcional)"),
                           choices = elegidas_primero(todas_vars, isolate(input$passive)), multiple = TRUE,
                           selected = intersect(isolate(input$passive), todas_vars),
                           options = opciones_ordenadas(t_("Categóricas o numéricas…"))),
            { session$userData$passive_choices <- todas_vars; group_adder_ui(ns("passive_grp"), d) },
            p(class = "c-hint", style = "margin-top:-8px",
              t_("No intervienen en los ejes: se describen sobre ellos (se ven al pulsar cada punto). Pueden ser categóricas o numéricas. Se excluyen los casos con datos perdidos en cualquiera de ellas.")))
        },
        arbol = tagList(
          selectInput(ns("a_dep"), t_("Variable que quieres explicar"), c(stats::setNames("", t_("Elige una…")), cats, nums),
                      selected = sel_keep("a_dep", c(cats, nums), "")),
          multi(c(cats, nums), t_("Variables explicativas"),
                t_("Categóricas o numéricas. Las numéricas con muchos valores se cortan en cinco tramos.")),
          div(class = "row g-2",
            div(class = "col-6", numericInput(ns("a_minsplit"), t_("Casos para dividir"), value = keep("a_minsplit", NA), min = 2, step = 10)),
            div(class = "col-6", numericInput(ns("a_minnode"), t_("Casos por nodo"), value = keep("a_minnode", NA), min = 1, step = 10))),
          p(class = "c-hint", style = "margin-top:-8px",
            t_("Vacías: 200 para dividir un nodo y 100 en cada nodo nuevo; con menos de 500 casos, 100 y 50.")),
          div(class = "row g-2",
            div(class = "col-6", numericInput(ns("a_merge"), t_("Para fusionar"), value = keep("a_merge", 0.95), min = 0.001, max = 0.999, step = 0.01)),
            div(class = "col-6", numericInput(ns("a_split"), t_("Para dividir"), value = keep("a_split", 0.05), min = 0.001, max = 0.999, step = 0.01))),
          p(class = "c-hint", style = "margin-top:-8px",
            t_("Criterios de significación. Con 0,95 se fusionan dos categorías si su diferencia tiene p mayor que 0,05; con 0,05 se divide un nodo si la p ajustada es menor.")),
          numericInput(ns("a_depth"), t_("Profundidad máxima"), value = keep("a_depth", NA), min = 1, step = 1),
          p(class = "c-hint", style = "margin-top:-8px",
            t_("Vacía: sin límite si la variable es categórica y tres niveles si es numérica.")),
          checkboxInput(ns("a_missing"), t_("Los valores perdidos de las explicativas son una categoría más"), value = keep("a_missing", FALSE)),
          bslib::accordion(open = FALSE, class = "mb-3",
            bslib::accordion_panel(t_("Opciones avanzadas"),
              selectizeInput(ns("a_force"), t_("Forzar las primeras divisiones (opcional)"),
                             choices = isolate(elegidas_para_forzar()), selected = isolate(input$a_force), multiple = TRUE,
                             options = opciones_ordenadas(t_("Variables explicativas, en orden…"))),
              p(class = "c-hint", style = "margin-top:-8px",
                t_("La primera divide el primer nivel del árbol, la segunda el segundo, aunque no sean las que más separan.")),
              checkboxInput(ns("a_exhaust"), t_("Búsqueda exhaustiva de fusiones"), value = keep("a_exhaust", FALSE)),
              p(class = "c-hint", style = "margin-top:-8px",
                t_("Sigue juntando categorías hasta dejar dos y se queda con la mejor agrupación; no usa el criterio para fusionar."))))),
        regresion = tagList(
          selectizeInput(ns("dep"), t_("Variables que quieres explicar"),
                         choices = elegidas_primero(c(cats, nums), isolate(input$dep)), multiple = TRUE,
                         selected = intersect(isolate(input$dep), c(cats, nums)),
                         options = opciones_ordenadas(t_("Una o varias; cada una tendrá su ecuación…"))),
          multi(c(cats, nums), t_("Variables explicativas"), t_("Pueden ser categóricas o numéricas."))),
        multiple = {
          sets <- mr_shown_sets(d)                   # los conjuntos ocultos no se ofrecen
          mr <- if (length(sets)) stats::setNames(paste0("mr:", names(sets)), vapply(sets, mr_label, "")) else character()
          # Solo conjuntos: una variable de texto, una de categorías o varias dicotomías se definen antes en Datos
          tagList(
            p(class = "c-hint", t_("Este análisis necesita al menos un conjunto de respuesta múltiple: cada una de sus opciones es un nodo.")),
            if (length(mr)) selectizeInput(ns("vars"), t_("Conjuntos de respuesta múltiple (obligatorio)"),
                                           choices = elegidas_primero(mr, prev), multiple = TRUE, selected = intersect(prev, mr),
                                           options = opciones_ordenadas(t_("Elige uno o varios conjuntos…")))
            else div(class = "alert alert-warning py-2", role = "status",
              tags$strong(if (length(mrsets(d))) t_("Todos los conjuntos están ocultos.") else t_("Todavía no hay ningún conjunto.")), " ",
              if (length(mrsets(d))) t_("Muestra alguno en el paso Datos para usarlo aquí.")
              else t_("Créalo en el paso Datos con «+ Conjunto de respuesta múltiple»: con varias preguntas de sí/no, con varias de categorías o con una variable de texto con las opciones separadas.")),
            if (length(mr)) tagList(
              selectizeInput(ns("cross"), t_("Cruzar con (opcional, como complemento)"), choices = elegidas_primero(cats, isolate(input$cross)),
                             multiple = TRUE, selected = intersect(isolate(input$cross), cats),
                             options = opciones_ordenadas(t_("Variables nominales u ordinales…"))),
              p(class = "c-hint", style = "margin-top:-8px",
                t_("Sus categorías aparecen como nodos de otro color, para ver qué opciones marcan más unos grupos que otros. Una variable numérica se puede agrupar antes en tramos en Datos."))))
        }
      )
    })

    # Nube de puntos: qué análisis sale de las activas elegidas («pca», «mca» o «famd»); algunas opciones
    # solo se ofrecen con uno de ellos
    output$activas <- renderText(scat_tipo(data(), input$vars) %||% "")
    outputOptions(output, "activas", suspendWhenHidden = FALSE)

    # Árbol: solo se pueden forzar las variables explicativas elegidas
    elegidas_para_forzar <- function() {
      d <- data()
      v <- intersect(setdiff(input$vars, input$a_dep), names(d))
      if (length(v)) labelled_choices(d, v) else character()
    }
    observeEvent(list(input$vars, input$a_dep), {
      if (!identical(input$type, "arbol")) return()
      ch <- elegidas_para_forzar()
      updateSelectizeInput(session, "a_force", choices = ch, selected = intersect(isolate(input$a_force), ch))
    })

    # Constructor del modelo de ecuaciones estructurales: añade líneas al texto del modelo
    add_model_line <- function(line) {
      cur <- trimws(input$model %||% "")
      updateTextAreaInput(session, "model", value = if (nzchar(cur)) paste0(cur, "\n", line) else line)
    }
    observeEvent(input$sb_add_reg, {
      ind <- setdiff(input$sb_indep, input$sb_dep)
      if (!length(ind)) return(showNotification(t_("Elige al menos una variable explicativa distinta de la explicada."), type = "error"))
      add_model_line(paste(input$sb_dep, "~", paste(ind, collapse = " + ")))
    })
    observeEvent(input$sb_add_lat, {
      nm <- trimws(input$sb_lat %||% "")
      if (!grepl(paste0("^", sem_nombre, "$"), nm, perl = TRUE)) return(showNotification(t_("El nombre de la variable latente debe empezar por una letra y no llevar espacios."), type = "error"))
      if (nm %in% names(data())) return(showNotification(t_("Ese nombre ya es el de una variable de los datos: elige otro."), type = "error"))
      if (length(input$sb_ind) < 2) return(showNotification(t_("Elige al menos dos indicadores (mejor tres o más)."), type = "error"))
      add_model_line(paste(nm, "=~", paste(input$sb_ind, collapse = " + ")))
    })
    observeEvent(input$sb_add_cor, {
      if (identical(input$sb_c1, input$sb_c2)) return(showNotification(t_("Elige dos variables distintas."), type = "error"))
      add_model_line(paste(input$sb_c1, "~~", input$sb_c2))
    })

    # Opciones de cada tipo de análisis (net_options() dice cuáles corresponden a cada uno)
    keep <- function(id, default) { v <- isolate(input[[id]]); if (is.null(v)) default else v }

    output$main_opts <- renderUI({
      o <- net_options(input$type %||% "factorial")
      tagList(
        if ("method" %in% o) selectInput(ns("method"), t_("Tipo de correlación"), t_n(cor_metodos),
          selected = keep("method", "pearson")),
        # Coincidencias e Incidencias: Haberman (con su significación) decide siempre qué enlaces se dibujan;
        # los demás estadísticos son columnas de más en los enlaces. En Correlaciones, el método de arriba decide
        # los enlaces y estos son otros métodos. Panel plegado, como las disposiciones.
        if ("otros" %in% o && "method" %in% o) bslib::accordion(open = FALSE, class = "mb-3",
          bslib::accordion_panel(t_("Otros métodos"),
            checkboxGroupInput(ns("otros"), NULL, inline = TRUE,
              choiceNames = lapply(names(cor_metodos), function(n) tags$span(sub(" \\(.*$", "", t_(n)), title = t_(cor_ayuda[[cor_metodos[[n]]]]))),
              choiceValues = unname(cor_metodos), selected = keep("otros", NULL)),
            p(class = "c-hint", style = "margin-top:-8px",
              t_("Los enlaces salen del tipo de correlación elegido arriba. Cada método marcado añade su correlación y su p a los enlaces "),
              t_("y a la tabla; no cambia qué enlaces salen. Kendall y Distancia no admiten pesos.")))),
        # Qué casos entran en cada correlación: no es un filtro, sino cómo se calcula
        if ("pairwise" %in% o) tagList(
          checkboxInput(ns("pairwise"), t_("Usar en cada pareja todos los casos disponibles"), value = keep("pairwise", FALSE)),
          p(class = "c-hint", style = "margin-top:-8px",
            t_("Si no, solo entran los casos con datos en todas las variables. Con «por pares» cada correlación lleva su número de casos. "),
            t_("La correlación parcial siempre usa solo los casos completos."))),
        if ("otros" %in% o && !"method" %in% o) bslib::accordion(open = FALSE, class = "mb-3",
          bslib::accordion_panel(t_("Otros estadísticos"),
            checkboxGroupInput(ns("otros"), NULL, inline = TRUE,
              choiceNames = lapply(names(otros_estadisticos), function(n) tags$span(t_(n), title = t_(otros_ayuda[[otros_estadisticos[[n]]]]))),
              choiceValues = unname(otros_estadisticos), selected = keep("otros", NULL)),
            p(class = "c-hint", style = "margin-top:-8px",
              t_("Se unen dos categorías cuando coinciden más de lo esperado (Haberman, con su significación). "),
              t_("Cada estadístico marcado se añade a los enlaces como una columna más; no cambia qué enlaces salen.")))),
        if ("order" %in% o) radioButtons(ns("order"), t_("Orden del modelo log-lineal"),
          t_n(c("2 · asociaciones entre pares" = 2, "3 · también entre tríos" = 3)), selected = keep("order", 2)),
        # Los ejes (forma de construir el plano) van en su propio panel plegado, igual que los conglomerados.
        # Etiquetas cortas (siglas); su significado sale al acercar el ratón.
        if ("axes" %in% o) {
          chk <- function(id, choices, label = NULL) checkboxGroupInput(ns(id), label, inline = TRUE,
            choiceNames = lapply(names(choices), function(n) tags$span(n, title = t_(axes_help[[choices[[n]]]]))),
            choiceValues = unname(choices), selected = keep(id, NULL))
          fila <- function(...) div(style = "display:flex; gap:10px; flex-wrap:wrap; align-items:flex-end", ...)
          todos <- c(axes_methods, axes_rotations)
          sel <- as.character(c(keep("axes", NULL), keep("rot", NULL)))
          bslib::accordion(open = FALSE, class = "mb-3",
            bslib::accordion_panel(t_("Ejes"),
              chk("axes", axes_methods, t_("Otros planos")),
              conditionalPanel("output.activas == 'pca'", ns = ns, chk("rot", axes_rotations)),
              conditionalPanel("(input.axes && input.axes.length) || (input.rot && input.rot.length)", ns = ns,
                fila(
                  div(title = t_("Añade una copia de cada plano, rotada, trasladada y reescalada para parecerse al plano elegido"),
                      checkboxInput(ns("procrustes"), "Procrustes", value = keep("procrustes", FALSE))),
                  conditionalPanel("input.procrustes", ns = ns,
                    selectInput(ns("align"), t_("Ajustar a"), width = "150px",
                      choices = c(stats::setNames("", t_("Por defecto")), stats::setNames(sel, names(todos)[match(sel, todos)])),
                      selected = keep("align", ""))))),
              fila(
                div(title = t_("Qué va en el eje horizontal: un factor (1 = el primero) o una variable numérica u ordinal"),
                    selectInput(ns("xaxis"), t_("Eje X"), choices = opciones_eje(isolate(data())),
                                selected = keep("xaxis", "1"), width = "170px")),
                div(title = t_("Qué va en el eje vertical: un factor (2 = el segundo) o una variable numérica u ordinal"),
                    selectInput(ns("yaxis"), t_("Eje Y"), choices = opciones_eje(isolate(data())),
                                selected = keep("yaxis", "2"), width = "170px")),
                div(title = t_("Factores con los que se calculan los conglomerados y las rotaciones"),
                    numericInput(ns("nfactors"), t_("Factores"), value = keep("nfactors", 2), min = 1, step = 1, width = "75px")),
                div(title = t_("Pone cada eje con media 0 y desviación 1"),
                    checkboxInput(ns("scale_axes"), t_("Tipificar"), value = keep("scale_axes", TRUE))))))
        },
        # Todo lo de conglomerados va junto en un panel plegado, como los filtros
        if (any(c("nclusters", "clusters") %in% o)) bslib::accordion(open = FALSE, class = "mb-3",
          bslib::accordion_panel(t_("Conglomerados"),
            if ("nclusters" %in% o) tagList(
              textInput(ns("nclusters"), t_("Número de conglomerados"), value = keep("nclusters", "auto"),
                        placeholder = "auto"),
              p(class = "c-hint", style = "margin-top:-8px",
                tags$code("auto"), t_(" para que se elija solo (por defecto), un número (3), un rango (2:4) o varios (3, 5); "),
                t_("también "), tags$code("auto, 2:6"), t_(". Con varios, el último colorea el gráfico. 0 = sin conglomerados.")),
              conditionalPanel("input.nclusters && input.nclusters.indexOf('auto') >= 0", ns = ns,
                selectInput(ns("index"), t_("Criterio para elegir el número (con «auto»)"), t_n(cluster_criteria),
                            selected = keep("index", "ch")),
                conditionalPanel("input.index == 'bic'", ns = ns,
                  p(class = "c-hint", style = "margin-top:-8px",
                    t_("El BIC estima clases o perfiles latentes para cada número de grupos: es más lento, no usa la ponderación y puede salir un solo grupo.")),
                  conditionalPanel("output.activas == 'famd'", ns = ns,
                    p(class = "c-hint", style = "margin-top:-8px",
                      t_("Con variables activas de los dos tipos no hay BIC: se usará Calinski-Harabasz.")))))),
            if ("clusters" %in% o) tagList(
              checkboxGroupInput(ns("clusters"), t_("Otros métodos de conglomerados (opcional)"),
                choices = t_n(cluster_methods), selected = keep("clusters", NULL)),
              p(class = "c-hint", style = "margin-top:-8px",
                t_("El color y la columna «Grupos» salen siempre de K-medias sobre los factores. Cada método marcado añade otra columna de grupos para compararlos. "),
                t_("Con «auto» se calculan para el número de grupos que se elija. No se aplican con 0 o 1 grupo.")),
              conditionalPanel("input.clusters && input.clusters.indexOf('latent') >= 0", ns = ns,
                conditionalPanel("output.activas != 'famd'", ns = ns,
                  p(class = "c-hint", style = "margin-top:-8px",
                    t_("Las clases latentes (con correspondencias) y los perfiles latentes (con componentes principales) se estiman sin ponderación. Necesitan bastantes variables y casos."))),
                conditionalPanel("output.activas == 'famd'", ns = ns,
                  p(class = "c-hint", style = "margin-top:-8px",
                    t_("Con variables activas de los dos tipos no se calculan clases ni perfiles latentes."))))),
            if ("clusters" %in% o) tagList(
              checkboxGroupInput(ns("comunidades"), t_("Comunidades de casos (opcional)"), inline = TRUE,
                choiceNames = as.list(unname(t_(names(comunidad_metodos)))), choiceValues = unname(comunidad_metodos),
                selected = keep("comunidades", NULL)),
              p(class = "c-hint", style = "margin-top:-8px",
                t_("Se une cada caso con los que más se le parecen en las variables activas y se buscan los grupos muy conectados entre sí. Cada algoritmo marcado añade una columna de grupos; cuántos salen no se elige.")),
              conditionalPanel("input.comunidades && input.comunidades.length", ns = ns,
                selectInput(ns("com_medida"), t_("Cómo se mide el parecido"), t_n(com_medidas), selected = keep("com_medida", "cosine")),
                conditionalPanel("input.com_medida != 'euclidean'", ns = ns,
                  radioButtons(ns("com_enlace"), t_("Con qué casos se une cada caso"), t_n(com_enlaces), selected = keep("com_enlace", "min"))),
                conditionalPanel("input.com_enlace != 'k' && input.com_medida != 'euclidean'", ns = ns,
                  numericInput(ns("com_min"), t_("Parecido mínimo (de 0 a 1)"), value = keep("com_min", 0.3), min = 0, max = 1, step = 0.05)),
                conditionalPanel("input.com_enlace == 'k' || input.com_medida == 'euclidean'", ns = ns,
                  numericInput(ns("com_k"), t_("Número de vecinos (vacío = una décima parte)"), value = keep("com_k", NA), min = 1, step = 1)))),
            if ("clusters" %in% o) conditionalPanel("(input.clusters && (input.clusters.indexOf('pam') >= 0 || input.clusters.indexOf('hclust') >= 0)) || (input.comunidades && input.comunidades.length)", ns = ns,
              checkboxInput(ns("force_clusters"), t_("Calcular PAM, jerárquico y comunidades aunque haya más de 5000 casos (lento y con mucha memoria)"),
                            value = keep("force_clusters", FALSE))))),
        # Todas las limitaciones de lo que se dibuja, juntas en un panel plegado y en este orden: primero las que
        # afectan a las relaciones (enlaces) y después las que afectan a los nodos (en la nube de puntos, los puntos).
        if (any(c(filtros_relaciones, filtros_nodos) %in% o)) {
          subtitulo <- function(txt) tags$h3(style = "font-size:14px; font-weight:600; margin:6px 0 8px", txt)
          bslib::accordion(open = FALSE, class = "mb-3",
            bslib::accordion_panel(t_("Filtros"),
              if (any(filtros_relaciones %in% o)) tagList(
                subtitulo(t_("Relaciones")),
                if ("pmax" %in% o) tagList(
                  numericInput(ns("pmax"), t_("Mostrar solo las relaciones con p menor que"), value = keep("pmax", 0.05),
                               min = 0, max = 1, step = 0.01),
                  p(class = "c-hint", style = "margin-top:-8px",
                    t_("Un número entre 0 y 1: 0,05 es lo habitual y 1 significa que no se filtra nada."),
                    if (identical(input$type, "loglineal"))
                      t_(" Con una cola (lo habitual) solo se dibujan asociaciones positivas y a partir de 0,5 no cambia nada.")
                    else if (isTRUE(input$type %in% tipos_unilaterales))
                      t_(" Aquí solo se dibujan asociaciones positivas, así que a partir de 0,5 no cambia nada."))),
                if ("bonferroni" %in% o) checkboxInput(ns("bonferroni"), t_("Corrección de Bonferroni (más exigente con muchas variables)"),
                                                       value = keep("bonferroni", FALSE)),
                if ("hide_neg" %in% o) checkboxInput(ns("hide_neg"), t_("Ocultar los efectos negativos"), value = keep("hide_neg", TRUE)),
                if ("twotails" %in% o) tagList(
                  checkboxInput(ns("twotails"), t_("Incluir también las asociaciones negativas (dos colas)"), value = keep("twotails", FALSE)),
                  p(class = "c-hint", style = "margin-top:-8px",
                    t_("Por defecto, una cola: solo se dibujan las asociaciones positivas. Con esta casilla salen también las que se dan "),
                    t_("menos de lo esperado, con otro color, y el p máximo vale para los dos lados.")))),
              if (any(filtros_nodos %in% o)) tagList(
                subtitulo(t_("Nodos")),
                if ("min_freq" %in% o) numericInput(ns("min_freq"), t_("Frecuencia mínima de una categoría (casos)"),
                                                    value = keep("min_freq", 0), min = 0),
                if ("degree" %in% o) numericInput(ns("degree"), t_("Ocultar nodos con menos de … enlaces"), value = keep("degree", 0), min = 0),
                if ("isolated" %in% o) checkboxInput(ns("isolated"), t_("Ocultar los nodos sin ningún enlace"), value = keep("isolated", TRUE)))))
        },
        # Disposiciones de los nodos, en su propio panel plegado, como los conglomerados. Cada una marcada
        # añade un plano que se elige en el gráfico; sin marcar ninguna se usa la automática (fuerzas).
        if ("layout" %in% o) bslib::accordion(open = FALSE, class = "mb-3",
          bslib::accordion_panel(t_("Disposición de los nodos"),
            checkboxGroupInput(ns("layout"), NULL, inline = TRUE,
              choiceNames = lapply(names(layout_planes), function(n) tags$span(t_(n), title = t_(layout_help[[layout_planes[[n]]]]))),
              choiceValues = unname(layout_planes), selected = keep("layout", NULL)),
            p(class = "c-hint", style = "margin-top:-8px",
              t_("Sin marcar ninguna, la automática (fuerzas). Cada disposición marcada añade un plano que eliges en el propio gráfico; "),
              t_("con el primero se abre. Con muchos nodos, algunas (MDS, DrL) tardan más.")))),
        if ("community" %in% o) selectInput(ns("community"), t_("Agrupar en comunidades"), t_n(community_methods),
          selected = keep("community", ""))
      )
    })

    # «Opciones gráficas», debajo de la ponderación y encima de «Opciones de texto»
    output$graph_opts <- renderUI({
      o <- net_options(input$type %||% "factorial")
      if (identical(input$type, "arbol")) return(opciones_arbol())
      # Nube de puntos: cómo se ve el gráfico y cuántos puntos tiene
      if ("biplot" %in% o) bslib::accordion(open = FALSE, class = "mb-3",
        bslib::accordion_panel(t_("Opciones gráficas"),
          checkboxInput(ns("biplot_act"), t_("Dibujar las variables activas"), value = keep("biplot_act", TRUE)),
          checkboxInput(ns("biplot_pas"), t_("Dibujar las variables pasivas"), value = keep("biplot_pas", FALSE)),
          conditionalPanel("input.biplot_act || input.biplot_pas", ns = ns,
            checkboxInput(ns("biplot_fit"), t_("Solo las que se ven bien en el plano"), value = keep("biplot_fit", FALSE))),
          p(class = "c-hint", style = "margin-top:-8px",
            t_("Cada categoría sale como un punto y cada variable numérica como una flecha. En el gráfico, el botón «Vectores» las quita y las pone.")),
          uiOutput(ns("color_ui")),
          radioButtons(ns("overlap"), t_("Puntos que se tapan"),
            choices = t_n(c("Dejarlos como están" = "none", "Separarlos un poco" = "jitter",
                            "Juntarlos: el tamaño dice cuántos son" = "patterns")),
            selected = keep("overlap", "none")),
          numericInput(ns("maxn"), t_("Máximo de puntos a representar"), value = keep("maxn", 2000), min = 1, step = 500),
          p(class = "c-hint", style = "margin-top:-8px",
            t_("Si hay más casos, se dibuja una muestra al azar de este tamaño. Súbelo para verlos todos (con muchos miles de puntos, el gráfico irá más lento)."))))
    })

    # Modalidades del dibujo del árbol: dependen de si la variable explicada es numérica u ordinal
    opciones_arbol <- function() {
      d <- data()
      y <- if (isTRUE(input$a_dep %in% names(d))) d[[input$a_dep]]
      metodo <- if (is.numeric(y) || is.logical(y)) "AID" else "CHAID"
      nodos <- arbol_nodos(metodo, is.ordered(y))
      np <- isolate(input$a_nodeplot) %||% ""
      bslib::accordion(open = FALSE, class = "mb-3",
        bslib::accordion_panel(t_("Opciones gráficas"),
          radioButtons(ns("a_treestyle"), t_("Estilo del árbol"), t_n(arbol_estilos), inline = TRUE,
                       selected = keep("a_treestyle", "boxes")),
          conditionalPanel("input.a_treestyle != 'classic'", ns = ns,
            if (length(nodos) > 1) selectInput(ns("a_nodeplot"), t_("Qué se dibuja en cada nodo"), t_n(nodos),
                                               selected = if (np %in% nodos) np else nodos[[1]])
            else p(class = "c-hint", t_("Cada nodo lleva una barra de porcentajes. El diagrama de caja necesita una variable explicada ordinal o numérica.")),
            if (length(nodos) > 1) tagList(
              conditionalPanel("input.a_nodeplot != 'bar'", ns = ns,
                selectInput(ns("a_whisker"), t_("Bigotes"), t_n(arbol_bigotes), selected = keep("a_whisker", "p5"))),
              conditionalPanel(if (metodo == "AID") "true" else "input.a_nodeplot == 'box'", ns = ns,
                checkboxInput(ns("a_shade"), t_("Color más intenso cuanto más se aleja del total"), value = keep("a_shade", TRUE)))))))
    }

    # Cambiar el dibujo no recalcula el árbol: se vuelve a dibujar el que hay
    observeEvent(list(input$a_treestyle, input$a_nodeplot, input$a_whisker, input$a_shade), {
      net <- current$net
      if (!es_arbol(net) || !identical(input$a_dep, current$spec$dep)) return()
      s <- current$spec
      s[c("treestyle", "nodeplot", "whisker", "shade")] <- NULL
      s <- c(s, compact(list(treestyle = input$a_treestyle, nodeplot = input$a_nodeplot,
                             whisker = input$a_whisker, shade = input$a_shade)))
      g <- arbol_grafico(s, attr(net, "arbol")$metodo, attr(net, "arbol")$ordenada)
      if (identical(g, attr(net, "arbol")$grafico)) return()
      attr(net, "arbol")$grafico <- g
      f <- tempfile(fileext = ".html")
      res <- tryCatch({ net_render_html(net, f); TRUE }, error = function(e) e)
      if (inherits(res, "error")) return(showNotification(error_es(res), type = "error"))
      unlink(current$html)
      current$net <- net; current$spec <- s; current$html <- f
    }, ignoreInit = TRUE)

    # Árbol: gráfico interactivo o fijo (plot() de mchaid), con un botón para pasar de uno a otro
    arbol_fijo <- reactiveVal(FALSE)
    observeEvent(input$ver_fijo, arbol_fijo(!arbol_fijo()))
    fijo <- reactive(arbol_fijo() && identical(current$spec$type, "arbol"))
    imagen_arbol <- reactive({
      req(fijo())
      arbol_png(current$net, tempfile(fileext = ".png"))
    })

    # «Colorear por»: los grupos o alguna de las variables del análisis
    output$color_ui <- renderUI({
      d <- data()
      vs <- unique(c(input$vars, input$passive, setdiff(c(input$xaxis, input$yaxis), c("1", "2"))))
      vs <- vs[vs %in% names(d)]
      metodos <- intersect(input$clusters, cluster_methods)
      if (identical(scat_tipo(d, input$vars), "famd")) metodos <- setdiff(metodos, "latent")
      coms <- intersect(input$comunidades, comunidad_metodos)
      ch <- c(stats::setNames("", t_("Grupos (K-medias)")),
              stats::setNames(paste0("g:", metodos[metodos != ""]),
                              vapply(metodos, function(m) paste0(t_("Grupos de"), " ", t_(names(cluster_methods)[cluster_methods == m])), "")),
              if (length(coms)) stats::setNames(paste0("g:", coms), paste0(t_("Comunidades"), " (", com_nombre(coms), ")")),
              if (length(vs)) labelled_choices(d, vs))
      sel <- isolate(input$color) %||% ""
      selectInput(ns("color"), t_("Colorear por"), ch, selected = if (sel %in% ch) sel else "")
    })

    # Si cambian las variables de los datos, las que se pueden poner en los ejes
    observeEvent(data(), {
      ch <- opciones_eje(data())
      for (e in c("xaxis", "yaxis")) updateSelectInput(session, e, choices = ch, selected = isolate(input[[e]]))
    }, ignoreInit = TRUE)

    # «Ajustar a» solo ofrece los planos marcados (más el de por defecto)
    observe({
      todos <- c(axes_methods, axes_rotations)
      sel <- as.character(c(input$axes, input$rot))
      cur <- isolate(input$align)
      updateSelectInput(session, "align",
        choices = c(stats::setNames("", t_("Por defecto")), stats::setNames(sel, names(todos)[match(sel, todos)])),
        selected = if (!is.null(cur) && cur %in% sel) cur else "")
    })

    # En Correlaciones, «Otros métodos» no repite el método principal
    observe({
      if (!identical(input$type, "correlaciones")) return()
      ch <- cor_metodos[cor_metodos != (input$method %||% "pearson")]
      updateCheckboxGroupInput(session, "otros",
        choiceNames = lapply(names(ch), function(n) tags$span(sub(" \\(.*$", "", t_(n)), title = t_(cor_ayuda[[ch[[n]]]]))),
        choiceValues = unname(ch), selected = intersect(isolate(input$otros), ch))
    })

    # «Opciones de texto»: título y nota (en la interfaz fija), tamaño del texto y, al final, cómo se llaman los nodos
    output$adv_opts <- renderUI({
      o <- net_options(input$type %||% "factorial")
      tagList(
        if (!identical(input$type, "arbol")) sliderInput(ns("cex"), t_("Tamaño del texto"), min = 0.6, max = 2, value = keep("cex", 1), step = 0.1),
        if ("labels" %in% o) {
          # en las redes de variables solo hay dos maneras (la etiqueta o el nombre de la variable) y en Respuesta
          # múltiple cuatro (con o sin el conjunto), con la etiqueta por defecto
          tp <- input$type %||% "factorial"
          est <- switch(tp, correlaciones = node_label_styles_var, multiple = node_label_styles_mr, node_label_styles)
          por_defecto <- if (identical(tp, "multiple")) "etiqueta" else "legible"
          sel <- keep("labels", por_defecto)
          selectInput(ns("labels"), t_("Nombres de los nodos"), t_n(est), selected = if (sel %in% est) sel else por_defecto)
        }
      )
    })


    # Solo se envían las opciones que corresponden al tipo de análisis elegido.
    spec <- reactive({
      t <- input$type %||% "factorial"
      o <- net_options(t)
      val <- function(k, v) if (k %in% o) v
      ftype <- if (t == "factorial") scat_tipo(data(), input$vars)
      compact(list(type = t, vars = input$vars, dep = if (t == "regresion") input$dep else if (t == "arbol") input$a_dep,
           minsplit = if (t == "arbol") arbol_numero(input$a_minsplit), minnode = if (t == "arbol") arbol_numero(input$a_minnode),
           depth = if (t == "arbol") arbol_numero(input$a_depth),
           mergalpha = if (t == "arbol") arbol_alfa(input$a_merge), spltalpha = if (t == "arbol") arbol_alfa(input$a_split),
           forcevars = if (t == "arbol") intersect(input$a_force, input$vars), exhaust = if (t == "arbol" && isTRUE(input$a_exhaust)) TRUE,
           treestyle = if (t == "arbol") input$a_treestyle, nodeplot = if (t == "arbol") input$a_nodeplot,
           whisker = if (t == "arbol") input$a_whisker, shade = if (t == "arbol") input$a_shade, missing = if (t == "arbol") isTRUE(input$a_missing),
           ftype = ftype,
           passive = if (t == "factorial") setdiff(input$passive, input$vars),
           weight = input$weight, title = input$title, note = input$note, cex = input$cex,
           cross = if (t == "multiple") input$cross,
           pmax = if ("pmax" %in% o) {
             v <- suppressWarnings(as.numeric(input$pmax))
             if (length(v) != 1 || is.na(v)) 0.05 else min(max(v, 0), 1)       # vacío o fuera de 0-1: lo habitual
           },
           hide_neg = if ("hide_neg" %in% o) isTRUE(input$hide_neg),
           isolated = if ("isolated" %in% o) isTRUE(input$isolated),
           otros = val("otros", as.character(input$otros)), method = val("method", input$method),
           community = val("community", input$community), layout = val("layout", input$layout),
           bonferroni = if ("bonferroni" %in% o) isTRUE(input$bonferroni),
           pairwise = if ("pairwise" %in% o) isTRUE(input$pairwise),
           twotails = if ("twotails" %in% o) isTRUE(input$twotails),
           min_freq = val("min_freq", input$min_freq), degree = val("degree", input$degree),
           nclusters = val("nclusters", input$nclusters), clusters = val("clusters", input$clusters),
           labels = val("labels", input$labels), maxn = val("maxn", input$maxn),
           biplot_act = if ("biplot" %in% o) isTRUE(input$biplot_act),
           biplot_pas = if ("biplot" %in% o) isTRUE(input$biplot_pas),
           biplot_fit = if ("biplot" %in% o) isTRUE(input$biplot_fit),
           overlap = if ("biplot" %in% o && isTRUE(input$overlap %in% c("jitter", "patterns"))) input$overlap,
           force_clusters = if ("clusters" %in% o && isTRUE(input$force_clusters)) TRUE,
           comunidades = val("clusters", input$comunidades),
           com_medida = if ("clusters" %in% o && length(input$comunidades) && isTRUE(input$com_medida != "cosine")) input$com_medida,
           com_enlace = if ("clusters" %in% o && length(input$comunidades) && identical(input$com_enlace, "k")) "k",
           com_min = if ("clusters" %in% o && length(input$comunidades)) input$com_min,
           com_k = if ("clusters" %in% o && length(input$comunidades)) input$com_k,
           index = if ("nclusters" %in% o && isTRUE(input$index %in% c("silhouette", "bic")) && nclusters_auto(input$nclusters)) input$index,
           # solo lo que sigue estando: una variable del análisis o los grupos de un método marcado
           color = if (t == "factorial" && isTRUE(input$color %in% c(input$vars, input$passive, input$xaxis, input$yaxis,
                                                                  paste0("g:", c(input$clusters, input$comunidades))))) input$color,
           axes = val("axes", c(input$axes, if (identical(ftype, "pca")) input$rot)),
           procrustes = if ("axes" %in% o && length(c(input$axes, input$rot)) && isTRUE(input$procrustes)) TRUE,
           align = if ("axes" %in% o && isTRUE(input$procrustes) && nzchar(input$align %||% "")) input$align,
           xaxis = if ("axes" %in% o && isTRUE(input$xaxis != "1")) valor_eje(input$xaxis),
           yaxis = if ("axes" %in% o && isTRUE(input$yaxis != "2")) valor_eje(input$yaxis),
           nfactors = if ("axes" %in% o && isTRUE(input$nfactors != 2)) input$nfactors,
           scale_axes = if ("axes" %in% o && isFALSE(input$scale_axes)) FALSE,
           name = if (t == "evolucion") input$t_name, start = if (t == "evolucion") input$t_start,
           end = if (t == "evolucion") input$t_end, group = if (t == "evolucion") input$t_group,
           info = if (t == "evolucion") input$t_info, model = if (t == "trayectorias") input$model,
           order = if ("order" %in% o) as.integer(input$order %||% 2)))
    })

    # El botón solo se activa con los argumentos obligatorios; si no, se dice debajo lo que falta. Se vuelve a
    # dibujar únicamente cuando cambia ese texto (reactiveVal no avisa si el valor es el mismo).
    falta <- reactiveVal(NULL)
    observe(falta(falta_para_analizar(data(), input$type %||% "factorial",
      list(vars = input$vars, dep = input$dep, a_dep = input$a_dep, model = input$model,
           t_name = input$t_name, t_start = input$t_start, t_end = input$t_end))))
    output$go_ui <- renderUI({
      f <- falta()
      boton <- actionButton(ns("go"), t_("Analizar"), class = "btn-primary btn-lg-c w-100")
      if (is.null(f)) return(boton)
      tagList(tagAppendAttributes(boton, disabled = NA, `aria-describedby` = ns("falta")),
              p(class = "c-falta", id = ns("falta"), role = "status", f))
    })

    observeEvent(input$go, {
      # si los resultados no se están viendo (móvil, o muy abajo), la página va hasta ellos
      session$onFlushed(function() session$sendCustomMessage("caring-ver-resultado", list(id = ns("resultado"))))
      s <- spec()
      d <- data()
      if (!nzchar(s$title %||% "")) { s$title <- default_net_title(d, s); s$auto_title <- TRUE }
      current$error <- NULL
      res <- withProgress(message = if (identical(s$type, "arbol")) t_("Calculando el árbol…") else t_("Calculando la red…"), value = 0.3, tryCatch({
        net <- suppressWarnings(net_build(d, s))
        incProgress(0.4, message = t_("Dibujando…"))
        f <- tempfile(fileext = ".html")
        net_render_html(net, f)
        list(net = net, html = f)
      }, error = function(e) e))
      if (inherits(res, "error")) {
        current$error <- error_es(res)
        current$html <- NULL
        return()
      }
      if (!is.null(current$html)) unlink(current$html)
      if (identical(s$type, "factorial")) {
        oa <- net_axes_omitidos(res$net, s)
        if (length(oa)) showNotification(type = "warning", duration = 15,
          paste0(t_("No se han calculado los planos: "), paste(t_(names(c(axes_methods, axes_rotations))[match(oa, c(axes_methods, axes_rotations))]), collapse = "; "),
                 t_(". NMF necesita datos sin valores negativos (no sirve con variables tipificadas ni con negativos); "),
                 t_("los demás pueden fallar si hay muy pocos casos o variables.")))
        for (f in attr(res$net, "comunidadesFallos")) showNotification(paste0(t_("Comunidades: "), f), type = "warning", duration = 15)
        om <- net_clusters_omitidos(res$net, s)
        if (identical(s$ftype, "famd") && "latent" %in% om) {
          showNotification(t_("Con variables activas de los dos tipos no se calculan clases ni perfiles latentes."), type = "warning", duration = 15)
          om <- setdiff(om, "latent")
        }
        falta <- paquetes_que_faltan(om, ftype = s$ftype)
        ac <- net_aviso_criterio(res$net, s)
        if (!is.null(ac)) showNotification(ac, type = "warning", duration = 15)
        if (length(falta)) showNotification(type = "warning", duration = 15,
          paste0(t_("No se han calculado: "), paste(t_(names(cluster_methods)[match(om, cluster_methods)]), collapse="; "),
                 t_(". Faltan paquetes de R: "), paste(falta, collapse = ", "), "."))
        else if ("latent" %in% om) showNotification(type = "warning", duration = 15,
          t_("No se han podido estimar las clases o perfiles latentes: suele deberse a que hay pocas variables o casos para ese número de grupos."))
        else if (length(om)) showNotification(type = "warning", duration = 15,
          paste0(t_("No se han calculado: "), paste(t_(names(cluster_methods)[match(om, cluster_methods)]), collapse="; "),
                 t_(". Suele deberse a que hay más de 5000 casos: PAM y el jerárquico necesitan todas las distancias "),
                 t_("entre casos y tardarían demasiado. K-medias sí se calcula con cualquier número de casos. "),
                 t_("Puedes forzarlos marcando «Calcular PAM, jerárquico y comunidades aunque haya más de 5000 casos».")))
      }
      if (identical(s$type, "arbol")) s$metodo <- attr(res$net, "arbol")$metodo   # decide las columnas de sus tablas
      current$net <- res$net; current$html <- res$html; current$spec <- s; current$title <- s$title
      current$datos <- if (s$type %in% c("factorial", "arbol")) columnas_nube(d, s)
      copia <- save_html_copy(res$html, s$title)
      if (!is.null(copia)) showNotification(paste(t_("Red guardada también en"), file.path(basename(dirname(copia)), basename(copia))),
                                            type = "message", duration = 4)
    })

    output$net_title <- renderText(current$title %||% t_("Red"))
    output$net_info <- renderText({
      if (is.null(current$net)) return(t_("Elige el tipo de análisis y las variables, y pulsa «Analizar»."))
      sm <- net_summary(current$net)
      if (current$spec$type == "arbol") {
        a <- attr(current$net, "arbol")
        return(paste0(a$metodo, " · ", fmt_int(a$n), t_(" casos"), " · ", a$nodos, t_(" nodos finales"), " · ",
                      t_("mínimos: %s para dividir y %s por nodo", a$minsplit, a$minnode)))
      }
      if (current$spec$type == "factorial") {
        nc <- attr(current$net, "nodoCaso")
        return(paste0(t_("Nube de puntos (factorial) · "), fmt_int(sm$nodes), t_(" puntos"),
                      if (!is.null(nc)) paste0(" (", fmt_int(sum(!is.na(nc))), t_(" casos"), ")")))
      }
      if (current$spec$type == "evolucion") return(paste0(t_("Evolución temporal · "), fmt_int(sm$nodes), t_(" periodos")))
      if (current$spec$type == "trayectorias") {
        return(paste0(t_("Ecuaciones estructurales · "), sm$nodes, t_(" variables · "), sm$links, t_(" relaciones · "),
                      attr(current$net, "fit_text") %||% ""))
      }
      paste0(t_(net_types[[current$spec$type]]$titulo),
             if (!is.na(sm$nodes)) paste0(" · ", sm$nodes, t_(" nodos")),
             " · ", sm$links, if (sm$links == 1) t_(" enlace") else t_(" enlaces"),
             if (net_pmax(current$spec) < 1 && !is.null(current$spec$pmax)) paste0(t_(" con p < "), pmax_txt(net_pmax(current$spec))) else "",
             if (sm$links == 0) paste0(t_(". Prueba a subir el valor de p en «Filtros»"),
               if (identical(current$spec$type, "regresion") && !isFALSE(current$spec$hide_neg)) t_(", «Ocultar los efectos negativos»") else "",
               t_(" o a añadir variables.")) else "")
    })

    output$net_actions <- renderUI({
      req(current$html)
      div(class = "d-flex flex-wrap gap-2",
        actionButton(ns("about"), t_("Sobre tus datos"), class = "btn-light-c c-about-btn"),
        if (identical(current$spec$type, "arbol")) actionButton(ns("ver_fijo"),
          if (fijo()) t_("Ver gráfico interactivo") else t_("Ver gráfico fijo"), class = "btn-light-c"),
        if (!fijo()) actionButton(ns("fullscreen"), t_("Pantalla completa"), class = "btn-light-c"),
        if (fijo()) downloadButton(ns("dl_png"), t_("Descargar imagen"), class = "btn-light-c", icon = NULL)
        else downloadButton(ns("dl_html"), t_("Descargar HTML"), class = "btn-light-c", icon = NULL),
        actionButton(ns("show_code"), t_("Código R"), class = "btn-light-c"),
        if (isTRUE(current$spec$type %in% c("factorial", "arbol")) && ctx$can_edit())
          actionButton(ns("guardar"), t_("Guardar en los datos…"), class = "btn-light-c"),
        actionButton(ns("add"), t_("+ Añadir al informe"), class = "btn-primary"))
    })

    output$net_view <- renderUI({
      if (!is.null(current$error)) {
        return(div(class = "c-empty", tags$h3(if (identical(input$type, "arbol")) t_("No se ha podido crear el árbol") else t_("No se ha podido crear la red")), div(class = "c-msg-error", current$error)))
      }
      if (is.null(current$html)) {
        return(div(class = "c-empty", HTML(as.character(net_placeholder_svg())),
                   p(t_("Aquí aparecerá la red interactiva."))))
      }
      if (fijo()) {
        png <- imagen_arbol()
        if (is.null(png)) return(div(class = "c-empty", p(t_("No se ha podido dibujar el gráfico fijo."))))
        return(div(style = "overflow:auto; padding:12px; text-align:center",
                   tags$img(src = data_uri(png, "image/png"), alt = current$title, style = "max-width:100%; height:auto")))
      }
      html <- paste(readLines(current$html, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
      # aislado de la aplicación (sin allow-same-origin): el HTML de la red no puede leer nada de la página que lo contiene
      tags$iframe(class = "c-net-frame", srcdoc = html, title = current$title, sandbox = "allow-scripts allow-downloads")
    })

    # Tablas del análisis debajo de la red (efectos marginales y coeficientes en la regresión,
    # asociaciones en el log-lineal…). Cada una la describe un proveedor (tabla_proveedores()); aquí solo
    # está lo común: se ordena por columnas, las casillas muestran u ocultan columnas en el navegador
    # (sin redibujar, así se conserva el orden) y el botón la guarda como resultado.
    # Las casillas solo valen cuando ya se han dibujado (NULL antes de eso significa «todas»).
    tabla_rx <- lapply(stats::setNames(nm = names(tabla_proveedores())), function(k) local({
      k <- k
      id <- function(x) paste0(x, "_", k)
      prov <- reactive({
        pv <- tabla_proveedor(current$spec$type, k)
        if (!is.null(pv) && identical(pv$clave, k)) pv           # solo si esta tabla es de este tipo
      })
      ok <- reactiveVal(FALSE)
      op <- reactive({ pv <- prov(); req(pv); pv$opts(input) })
      sel <- function() {
        pv <- prov(); s <- input[[id("tabla_cols")]]
        if (is.null(pv) || (is.null(s) && !ok())) return(NULL)
        # las casillas de otro análisis (aún sin recrear) no valen para este
        if (length(s) && !all(s %in% names(tipos_prov(pv, current$spec)))) return(NULL)
        s %||% character()
      }
      tabla <- reactive({
        req(current$net)
        pv <- prov(); req(pv)
        s <- isolate(sel())
        pv$build(data(), current$net, current$spec, op(),
                 ocultas = if (is.null(s)) character() else setdiff(names(tipos_prov(pv, current$spec)), s))
      })
      output[[id("tabla_table")]] <- reactable::renderReactable(tabla()$widget)
      output[[id("tabla_hint")]] <- renderUI({ pv <- prov(); req(pv); p(class = "c-hint", pv$hint(op())) })
      output[[id("tabla_note")]] <- renderUI(if (length(tabla()$note) && nzchar(tabla()$note))
        div(class = "small-2", style = "margin-top:8px", tabla()$note))

      # Mostrar u ocultar tipos de columna. Solo depende de las casillas: cada red nueva las recrea
      # todas marcadas y eso lo vuelve a disparar.
      observeEvent(input[[id("tabla_cols")]], ignoreNULL = FALSE, {
        if (!is.null(input[[id("tabla_cols")]])) ok(TRUE)
        s <- sel(); tb <- isolate(tabla())
        if (is.null(s) || is.null(tb)) return()
        ocultas <- unname(unlist(tb$ids[setdiff(names(tb$ids), s)]))
        session$sendCustomMessage("caring-hide-columns", list(id = ns(id("tabla_table")), hidden = as.list(ocultas)))
      })

      # La tabla se guarda como un resultado más de tipo «tabla»: así entra en informes y presentaciones
      observeEvent(input[[id("add_tabla")]], {
        req(current$net)
        pv <- prov(); req(pv)
        if (!ctx$can_edit()) return(showNotification(t_("Proyecto de solo lectura."), type = "error"))
        s <- sel()
        sp <- c(current$spec, pv$spec_extra(op(), s))
        tab <- pv$df(data(), current$net, sp, s)
        if (is.null(tab)) return(showNotification(pv$vacio, type = "error"))
        titulo <- paste0(pv$resultado, " · ", current$title)
        png <- tempfile(fileext = ".png")
        on.exit(unlink(png))
        save_table_png(tab, titulo, png)
        obj <- list(table = tab, subtitle = current$title, spec = sp, stats = pv$nota(data(), current$net, sp))
        foto <- filtro_foto(ctx$proj$original, ctx$proj$recipe, ctx$proj$dir)
        save_result(ctx$proj$dir, "tabla", titulo, obj, png = png, source = "Análisis",
                    data_hash = if (!length(foto$filtro)) recipe_hash(ctx$proj$recipe), filtro = foto$filtro, nota = foto$nota)
        ctx$results_changed()
        if (!avisar_sin_imagen(png, "La tabla"))
          showNotification(t_("Tabla añadida a los resultados del proyecto. La encontrarás en Informes."), type = "message")
      })
      list(prov = prov, op = op, tabla = tabla, id = id)
    }))

    output$net_tabla <- renderUI({
      req(current$net)
      claves <- names(tablas_de(current$spec$type))
      req(length(claves))
      factorial <- identical(current$spec$type, "factorial")
      secciones <- lapply(claves, function(k) {
        rx <- tabla_rx[[k]]; pv <- rx$prov()
        if (is.null(pv) || is.null(isolate(rx$tabla()))) return(NULL)
        seccion <- div(class = "c-margins", style = "padding:16px 20px 20px; border-top:1px solid #E3E3E3",
          tags$h3(style = "font-size:17px", pv$titulo),
          uiOutput(ns(rx$id("tabla_hint"))),
          div(class = "d-flex flex-wrap column-gap-4",
            pv$ui_extra(ns, isolate(rx$op())),
            { tp <- tipos_prov(pv, current$spec)
              checkboxGroupInput(ns(rx$id("tabla_cols")), t_("Columnas que se muestran"), inline = TRUE,
                choices = stats::setNames(names(tp), t_(unname(tp))), selected = names(tp)) }),
          # las tablas largas se pueden limitar a algunas variables
          if (!is.null(pv$filtro)) { ch <- pv$filtro(data(), current$net, current$spec)
            div(class = "c-tags", checkboxGroupInput(ns(rx$id("tabla_filtro")), t_("Variables (sin marcar ninguna, todas)"),
              choices = ch, inline = TRUE, selected = intersect(isolate(input[[rx$id("tabla_filtro")]]), ch))) },
          # volver al orden con el que sale la tabla, sin redibujarla
          div(class = "text-end", tags$a(href = "#", class = "small-2", title = t_("Quitar la ordenación por columnas"),
            onclick = sprintf("var t = Reactable.getInstance('%s'); t.setSortBy((t.initialState && t.initialState.sortBy) || []); return false;",
                              ns(rx$id("tabla_table"))), t_("↺ Orden inicial"))),
          reactable::reactableOutput(ns(rx$id("tabla_table"))),
          div(style = "margin-top:10px", actionButton(ns(rx$id("add_tabla")), t_("+ Añadir la tabla al informe"), class = "btn-primary")),
          uiOutput(ns(rx$id("tabla_note"))))
        # en la nube de puntos cada tabla se ve en su vista (factores o grupos) y las adicionales si se marcan
        cond <- if (factorial) scat_condicion(k, length(scat_agrupaciones(current$net)) > 0)
        if (is.null(cond)) seccion else conditionalPanel(cond, ns = ns, seccion)
      })
      # En la nube de puntos, encima de las tablas, qué solución y agrupación describen
      controles <- if (factorial) scat_controles(ns, current$net, current$spec, isolate(list(
        vista = input$scat_vista, sol = input$scat_sol, grupo = input$scat_grupo, con = input$scat_con,
        extra = c(input$scat_extra_f, input$scat_extra_g))))
      tagList(controles, secciones)
    })

    # Guardar en los datos las puntuaciones y los conglomerados de la nube que se está viendo
    columnas_nube <- function(d, s) as.data.frame(d)[intersect(unique(c(if (s$type == "arbol") s$dep, s$vars, scat_pasivas(s), s$weight)), names(d))]
    opciones_guardar <- reactiveVal(NULL)
    observeEvent(input$guardar, {
      req(current$net)
      d <- data()
      # si las variables de la nube han cambiado desde que se creó, lo guardado no sería lo que se ve
      if (!identical(columnas_nube(d, current$spec), current$datos))
        return(showNotification(if (identical(current$spec$type, "arbol")) t_("Los datos han cambiado desde que se creó el árbol: pulsa «Analizar» otra vez.")
                                else t_("Los datos han cambiado desde que se creó la nube: pulsa «Analizar» otra vez."), type = "warning"))
      o <- puntuaciones_opciones(d, current$net, current$spec)
      req(o)
      opciones_guardar(o)
      filas <- function(clases) lapply(which(o$clase %in% clases), function(k) div(class = "row g-2 align-items-center",
        div(class = "col-7", checkboxInput(ns(paste0("gu_si_", k)), o$etiqueta[k], value = o$marcado[k])),
        div(class = "col-5", textInput(ns(paste0("gu_nom_", k)), NULL, value = o$nombre[k], width = "100%"))))
      pie <- tagList(modalButton(t_("Cancelar")), actionButton(ns("guardar_ok"), t_("Guardar"), class = "btn-primary"))
      if (es_arbol(current$net)) return(showModal(modalDialog(title = t_("Guardar en los datos"), size = "l", easyClose = TRUE,
        p(class = "c-hint", t_("Cada marca crea una variable, con el nombre de la derecha. Sirven en Tablas y en Análisis, y el paso se puede quitar del historial.")),
        tags$h3(style = "font-size:15px", t_("Segmentos")), filas("segmento"),
        p(class = "c-hint", t_("Variable nominal: cada valor es un nodo final del árbol, descrito por las categorías que lo definen.")),
        tags$h3(style = "font-size:15px", t_("Predicciones")), filas("prediccion"),
        p(class = "c-hint", if (attr(current$net, "arbol")$metodo == "AID") t_("A cada caso, la media de su nodo.")
                            else t_("A cada caso, la categoría más frecuente de su nodo.")),
        p(class = "c-hint", paste0(t_("Se calculan con los casos del análisis."),
                                   " ", t_("Si luego añades casos con respuestas que aún no había, quedarán sin valor."))),
        footer = pie)))
      showModal(modalDialog(title = t_("Guardar en los datos"), size = "l", easyClose = TRUE,
        p(class = "c-hint", t_("Cada marca crea una variable, con el nombre de la derecha. Sirven en Tablas y en Análisis, y el paso se puede quitar del historial.")),
        tags$h3(style = "font-size:15px", t_("Puntuaciones")), filas(c("factor", "rotado")),
        if (any(o$clase == "grupo")) tagList(tags$h3(style = "font-size:15px", t_("Conglomerados")), filas("grupo")),
        p(class = "c-hint", paste0(t_("Se calculan con todos los casos del análisis. Se agrupan en «Puntuaciones» y «Conglomerados»."),
                                   " ", t_("Si luego añades casos con respuestas que aún no había, quedarán sin valor."))),
        footer = pie))
    })
    observeEvent(input$guardar_ok, {
      o <- opciones_guardar()
      req(o, current$net)
      si <- vapply(seq_len(nrow(o)), function(k) isTRUE(input[[paste0("gu_si_", k)]]), logical(1))
      o$nombre <- vapply(seq_len(nrow(o)), function(k) input[[paste0("gu_nom_", k)]] %||% o$nombre[k], "")
      d <- data()
      paso <- withProgress(message = t_("Guardando en los datos…"), value = 0.4,
        tryCatch(paso_puntuaciones(d, current$net, current$spec, o[si, , drop = FALSE]), error = function(e) e))
      if (inherits(paso, "error")) return(showNotification(error_es(paso), type = "error"))
      if (!ctx$add_step(paso)) return()
      removeModal()
      showNotification(if (identical(paso$origen, "arbol")) t_("Guardado en Datos: %s.", paste(vapply(paso$vars, function(v) paste0("«", v$to, "» (", v$grupo, ")"), ""), collapse = ", "))
                       else t_("Guardadas %s variables. Están en Datos, en los grupos «Puntuaciones» y «Conglomerados».", length(paso$vars)),
                       type = "message", duration = 8)
    })

    observeEvent(input$about, {
      req(current$net)
      about_modal(tryCatch(explain_network(data(), current$spec, current$net),
                           error = function(e) p(t_("No se ha podido preparar la explicación: "), error_es(e))))
    })

    observeEvent(input$fullscreen, {
      req(current$html)
      session$sendCustomMessage("caring-open-html",
        list(html = paste(readLines(current$html, warn = FALSE, encoding = "UTF-8"), collapse = "\n"), title = current$title))
    })

    output$dl_html <- downloadHandler(
      filename = function() paste0(safe_filename(current$title), ".html"),
      content = function(file) file.copy(current$html, file)
    )

    output$dl_png <- downloadHandler(
      filename = function() paste0(safe_filename(current$title), ".png"),
      content = function(file) file.copy(imagen_arbol(), file)
    )

    observeEvent(input$show_code, {
      req(current$spec)
      showModal(modal_codigo(session$ns, if (identical(current$spec$type, "arbol")) t_("Código R de este árbol") else t_("Código R de esta red"),
        t_("Para reproducirla, ejecuta primero el script de preparación de datos (botón «Código R» de la barra del proyecto)."),
        caring = net_code_caring(current$spec, data()), nativo = net_code(current$spec, data(), current$net)))
    })

    observeEvent(input$add, {
      req(current$net)
      if (!ctx$can_edit()) return(showNotification("Proyecto de solo lectura.", type = "error"))
      sin_imagen <- FALSE
      withProgress(message = t_("Guardando la red y su imagen…"), value = 0.4, {
        png <- tempfile(fileext = ".png")
        r <- net_render(current$net, tempfile(fileext = ".html"), png)
        foto <- filtro_foto(ctx$proj$original, ctx$proj$recipe, ctx$proj$dir)
        save_result(ctx$proj$dir, "red", current$title, data_hash = if (!length(foto$filtro)) recipe_hash(ctx$proj$recipe),
                    filtro = foto$filtro, nota = foto$nota,
                    list(spec = current$spec, summary = net_summary(current$net)),
                    png = r$png, html = current$html, source = "Análisis")
        sin_imagen <- avisar_sin_imagen(r$png, "La red")      # antes de borrar la imagen temporal
        unlink(c(png, r$html))
      })
      ctx$results_changed()
      if (!sin_imagen)
        showNotification(t_("Red añadida a los resultados del proyecto. La encontrarás en Informes."), type = "message")
    })
  })
}

default_net_title <- function(d, s) {
  base <- t_(net_types[[s$type]]$titulo)
  if (s$type == "evolucion") return(paste(base, "·", if (length(s$name) && s$name %in% names(d)) var_label(d, s$name) else ""))
  if (s$type == "trayectorias") return(base)
  if (s$type == "arbol") return(paste(base, "·", if (length(s$dep) && s$dep %in% names(d)) var_label(d, s$dep) else ""))
  if (s$type == "regresion" && length(s$dep) && any(nzchar(s$dep))) return(paste(base, "·", paste(vapply(s$dep, function(v) var_label(d, v), ""), collapse = ", ")))
  vars <- s$vars
  nombre <- function(v) if (startsWith(v, "mr:")) mr_label(mrsets(d)[[sub("^mr:", "", v)]] %||% list(name = v)) else var_label(d, v)
  if (s$type == "multiple" && length(s$cross)) {
    return(paste(base, "·", paste(vapply(vars, nombre, ""), collapse = ", "), t_("según"),
                 paste(tolower(vapply(s$cross, function(v) var_label(d, v), "")), collapse = ", ")))
  }
  if (length(vars) && length(vars) <= 3) paste(base, "·", paste(vapply(vars, nombre, ""), collapse = ", "))
  else paste(base, "·", length(vars), "variables")
}

# Las listas de los ejes: los factores y las variables con orden (numéricas u ordinales)
opciones_eje <- function(d) {
  v <- names(d)[vapply(d, function(x) is.numeric(x) || is.ordered(x), logical(1))]
  list_ <- stats::setNames(as.character(1:10), paste("Factor", 1:10))
  if (!length(v)) return(as.list(list_))
  stats::setNames(list(as.list(list_), as.list(stats::setNames(v, vapply(v, function(x) var_label(d, x), "")))),
                  c(t_("Factores"), t_("Variables")))
}
# Lo elegido en la lista, como va en la especificación: un número de factor o el nombre de la variable
valor_eje <- function(x) { n <- suppressWarnings(as.integer(x)); if (is.na(n)) as.character(x) else n }

# Con la primera categoría como base, marginsTable pone una fila «ref.» por cada variable cualitativa.
# Se quitan esas filas y cada categoría que queda se rotula «Variable: Categoría vs. Referencia».
margins_vs_base <- function(cuerpo, cab, vs = TRUE) {
  ef <- which(cab == "M.Ef.")
  if (!length(ef) || !nrow(cuerpo)) return(cuerpo)
  es_ref <- apply(cuerpo[, ef, drop = FALSE] == "ref.", 1, any)
  et <- cuerpo[, 1]
  refs <- et[es_ref]                                   # «Género: Mujer»
  pref <- vapply(strsplit(refs, ": ", fixed = TRUE), `[`, "", 1)
  cat_ref <- substring(refs, nchar(pref) + 3)
  for (i in which(!es_ref)) {
    k <- which(startsWith(et[i], paste0(pref, ": ")))
    if (vs && length(k)) et[i] <- paste0(et[i], " vs. ", cat_ref[k[which.max(nchar(pref[k]))]])
  }
  cuerpo[, 1] <- et
  cuerpo[!es_ref, , drop = FALSE]
}

# Efectos marginales de una regresión en red (netCoin::marginsTable), en partes: filas de datos,
# fila de totales, pie (n y R² de cada modelo), nombres de columna y bloque (variable explicada) de
# cada columna. marginsTable devuelve texto ya formateado («+0.9», «(0.06)», «***»).
# Devuelve NULL si no se puede construir.
margins_parts <- function(d, net, spec, contrast = "gw", vs = TRUE) {
  m <- tryCatch({
    # Las versiones de netCoin anteriores a la que corrige marginsTable buscan la columna «name»;
    # con language = "es" se llama «nombre». Se renombra en una copia (no hace daño con las nuevas).
    nm <- net$options$nodeName %||% "name"
    if (nm != "name" && nm %in% names(net$nodes)) {
      net$nodes$name <- net$nodes[[nm]]; net$nodes[[nm]] <- NULL; net$options$nodeName <- "name"
    }
    netCoin::marginsTable(net, contrast = contrast)
  }, error = function(e) NULL)
  if (is.null(m)) return(NULL)
  grp <- attr(m, "group"); rn <- rownames(m); m <- unclass(m); attr(m, "group") <- NULL
  # coma decimal, como en el resto de la aplicación («ref.» se deja: margins_vs_base lo busca)
  m[, -1] <- ifelse(m[, -1] == "ref.", m[, -1], sub(".", ",", m[, -1], fixed = TRUE))
  cuerpo <- m[!rn %in% c("totalRow", "row"), , drop = FALSE]
  if (identical(contrast, "base")) cuerpo <- margins_vs_base(cuerpo, colnames(m), vs)
  if (!nrow(cuerpo)) return(NULL)
  # nombre de cada bloque: la variable explicada (con «: categoría» si es una dicotómica)
  etiq <- function(g) {
    if (!nzchar(g)) return("")
    dep <- spec$dep[nzchar(spec$dep)]
    if (g %in% dep) return(var_label(d, g))
    for (v in dep) if (startsWith(g, paste0(v, "_"))) return(paste0(var_label(d, v), ": ", substring(g, nchar(v) + 2)))
    g
  }
  list(cuerpo = cuerpo, total = m[rn == "totalRow", , drop = FALSE], pie = m[rn == "row", , drop = FALSE],
       cab = colnames(m), gl = vapply(grp, etiq, ""))
}

# Tipos de columna que se pueden mostrar u ocultar (nombre en marginsTable → texto del control)
margins_tipos <- c("(n)" = "Casos (n)", "Marg." = "Nivel marginal", "M.Ef." = "Efecto",
                   "St.Er." = "Error estándar", "sig." = "Significación")

# Nota con el n y la R² de cada modelo
margins_note <- function(pr) {
  if (nrow(pr$pie) < 2) return(NULL)
  nota <- vapply(unique(pr$gl[nzchar(pr$gl)]), function(g) {
    j <- which(pr$gl == g)
    v <- function(i) { x <- pr$pie[i, j]; x[nzchar(x)][1] }
    paste0(g, ": n = ", v(1), ", R² = ", v(2))
  }, "")
  paste(nota, collapse = " · ")
}

# La misma tabla como data.frame de texto, para guardarla en los resultados e incluirla en informes
# y presentaciones: una columna por cada medida de cada variable explicada («Variable · Marg.»).
# `tipos` son las medidas que se muestran (columnas de margins_tipos); NULL, todas.
margins_df <- function(d, net, spec, tipos = NULL, contrast = "gw", vs = TRUE) {
  pr <- margins_parts(d, net, spec, contrast, vs)
  if (is.null(pr)) return(NULL)
  # el n y la R² de cada modelo van en la columna «Marg.»: sin ella no se pueden mostrar
  m <- if (is.null(tipos) || "Marg." %in% tipos) rbind(pr$total, pr$cuerpo, pr$pie) else rbind(pr$total, pr$cuerpo)
  m[m[, 1] == "R2", 1] <- "R²"
  nombres <- ifelse(nzchar(pr$gl), paste0(pr$gl, " · ", pr$cab), pr$cab)
  nombres[1] <- "Variable"; nombres[2] <- "n"
  df <- as.data.frame(m, stringsAsFactors = FALSE, optional = TRUE)
  names(df) <- make.unique(nombres, sep = " ")
  if (!is.null(tipos)) df <- df[c(TRUE, pr$cab[-1] %in% tipos)]
  rownames(df) <- NULL
  df
}

# Tabla de efectos marginales como tabla ordenable (reactable). Se guarda el número que hay detrás
# de cada celda para ordenar bien, y se muestra el texto de marginsTable.
margins_reactable <- function(d, net, spec, contrast = "gw", ocultas = character(), vs = TRUE) {
  pr <- margins_parts(d, net, spec, contrast, vs)
  if (is.null(pr)) return(NULL)
  cuerpo <- pr$cuerpo; total <- pr$total; cab <- pr$cab; gl <- pr$gl
  num <- function(x, estrellas) {
    if (estrellas) return(nchar(x))
    suppressWarnings(as.numeric(gsub("[^0-9eE.+-]", "", sub(",", ".", x, fixed = TRUE))))   # vacíos quedan como NA
  }
  ids <- paste0("c", seq_along(cab))
  tab <- data.frame(cuerpo[, 1], stringsAsFactors = FALSE)
  for (j in seq_along(cab)[-1]) tab[[j]] <- num(cuerpo[, j], cab[j] == "sig.")
  names(tab) <- ids
  cols <- lapply(seq_along(cab), function(j) {
    local({
      jj <- j
      reactable::colDef(
        name = if (jj == 1) "Variable" else cab[jj], align = if (jj == 1) "left" else "right",
        minWidth = if (jj == 1) 190 else 70, sortNALast = TRUE,
        show = !cab[jj] %in% ocultas,
        cell = function(value, index) cuerpo[index, jj],
        footer = if (nrow(total)) total[1, jj] else NULL)
    })
  })
  names(cols) <- ids
  grupos <- lapply(unique(gl[nzchar(gl)]), function(g) reactable::colGroup(name = g, columns = ids[gl == g]))
  widget <- reactable::reactable(tab, columns = cols, columnGroups = if (length(grupos)) grupos,
    sortable = TRUE, pagination = FALSE, compact = TRUE, striped = TRUE, highlight = TRUE,
    language = reactable_es(), defaultColDef = reactable::colDef(headerStyle = list(whiteSpace = "nowrap")))
  widget <- reactable_sort_memoria(widget)
  # ids de las columnas de cada medida (una por variable explicada), para mostrarlas u ocultarlas
  tipos <- stats::setNames(lapply(names(margins_tipos), function(t) ids[cab == t]), names(margins_tipos))
  list(widget = widget, note = margins_note(pr), cab = cab, ids = tipos)
}
