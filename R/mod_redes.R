# Paso 3 · Redes ----------------------------------------------------------------------------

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
        div(class = "c-card c-card-pad",
          uiOutput(ns("var_inputs")),
          uiOutput(ns("main_opts")),
          selectInput(ns("weight"), t_("Ponderar por"), choices = stats::setNames("", t_("Sin ponderar"))),
          bslib::accordion(open = FALSE, class = "mb-3",
            bslib::accordion_panel(t_("Opciones de texto"),
              textInput(ns("title"), t_("Título del gráfico")),
              textInput(ns("note"), t_("Nota al pie")),
              uiOutput(ns("adv_opts"))
            )
          ),
          actionButton(ns("go"), t_("Crear red"), class = "btn-primary btn-lg-c w-100")
        )
      ),
      div(class = "col-xl-9 col-lg-8",
        div(class = "c-card",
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
          # Dos modelos distintos: correspondencias múltiples (cualitativas) y componentes principales (cuantitativas)
          ft <- input$f_type
          if (!isTRUE(ft %in% c("mca", "pca"))) ft <- if (length(cats) >= 2 || !length(nums)) "mca" else "pca"
          act <- if (ft == "mca") cats else nums
          todas_vars <- c(cats, nums)
          tagList(
            radioButtons(ns("f_type"), t_("Tipo de análisis"), selected = ft,
              choiceValues = c("mca", "pca"),
              choiceNames = c(t_("Correspondencias (variables cualitativas)"),
                              t_("Factorial (variables cuantitativas)"))),
            selectizeInput(ns("vars"), t_("Variables activas"), choices = elegidas_primero(act, prev), multiple = TRUE,
                           selected = intersect(prev, act),
                           options = opciones_ordenadas(t_("Elige variables…"))),
            { session$userData$vars_choices <- act; group_adder_ui(ns("vars_grp"), d) },
            p(class = "c-hint", style = "margin-top:-8px",
              if (ft == "mca") t_("Categóricas. Construyen los ejes. Las numéricas se pueden agrupar en tramos en Datos.")
              else t_("Numéricas. Construyen los ejes.")),
            selectizeInput(ns("passive"), t_("Variables pasivas (opcional)"),
                           choices = elegidas_primero(todas_vars, isolate(input$passive)), multiple = TRUE,
                           selected = intersect(isolate(input$passive), todas_vars),
                           options = opciones_ordenadas(t_("Categóricas o numéricas…"))),
            { session$userData$passive_choices <- todas_vars; group_adder_ui(ns("passive_grp"), d) },
            p(class = "c-hint", style = "margin-top:-8px",
              t_("No intervienen en los ejes: se describen sobre ellos (se ven al pulsar cada punto). Pueden ser categóricas o numéricas. Se excluyen los casos con datos perdidos en cualquiera de ellas.")))
        },
        regresion = tagList(
          selectizeInput(ns("dep"), t_("Variables que quieres explicar"),
                         choices = elegidas_primero(c(cats, nums), isolate(input$dep)), multiple = TRUE,
                         selected = intersect(isolate(input$dep), c(cats, nums)),
                         options = opciones_ordenadas(t_("Una o varias; cada una tendrá su ecuación…"))),
          multi(c(cats, nums), t_("Variables explicativas"), t_("Pueden ser categóricas o numéricas."))),
        multiple = {
          sets <- mr_shown_sets(d)                   # los conjuntos ocultos no se ofrecen
          mr <- if (length(sets)) stats::setNames(paste0("mr:", names(sets)), vapply(sets, mr_label, "")) else character()
          ch <- c(mr, if (length(txt)) stats::setNames(unname(txt), paste(t_("Texto:"), names(txt))))
          tagList(
            selectizeInput(ns("vars"), t_("Conjuntos de respuesta múltiple"), choices = elegidas_primero(ch, prev), multiple = TRUE,
                           selected = intersect(prev, ch),
                           options = opciones_ordenadas(t_("Elige uno o varios conjuntos…"))),
            if (!length(mrsets(d))) p(class = "c-hint", style = "margin-top:-8px",
              t_("Todavía no hay conjuntos. Créalos en el paso Datos con «+ Conjunto de respuesta múltiple»"),
              if (length(txt)) t_(" o elige una variable de texto con las opciones separadas.") else "."),
            conditionalPanel("input.vars && input.vars.some(function(v){ return v.indexOf('mr:') !== 0; })", ns = ns,
              textInput(ns("sep"), t_("Separador de las opciones (variables de texto)"), value = isolate(input$sep) %||% ";")),
            selectizeInput(ns("cross"), t_("Cruzar con (opcional)"), choices = elegidas_primero(cats, isolate(input$cross)),
                           multiple = TRUE, selected = intersect(isolate(input$cross), cats),
                           options = opciones_ordenadas(t_("Variables categóricas…"))),
            p(class = "c-hint", style = "margin-top:-8px",
              t_("Las categorías de estas variables aparecen como nodos de otro color, para ver qué opciones marcan más unos grupos que otros.")))
        }
      )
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
      if (!grepl("^[A-Za-z][A-Za-z0-9_.]*$", nm)) return(showNotification(t_("El nombre de la variable latente debe empezar por una letra y no llevar espacios."), type = "error"))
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
              conditionalPanel("input.f_type == 'pca'", ns = ns, chk("rot", axes_rotations)),
              conditionalPanel("(input.axes && input.axes.length) || (input.rot && input.rot.length)", ns = ns,
                fila(
                  div(title = t_("Añade una copia de cada plano, rotada, trasladada y reescalada para parecerse al plano elegido"),
                      checkboxInput(ns("procrustes"), "Procrustes", value = keep("procrustes", FALSE))),
                  conditionalPanel("input.procrustes", ns = ns,
                    selectInput(ns("align"), t_("Ajustar a"), width = "150px",
                      choices = c(stats::setNames("", t_("Por defecto")), stats::setNames(sel, names(todos)[match(sel, todos)])),
                      selected = keep("align", ""))))),
              fila(
                div(title = t_("Factor del eje horizontal (1 = el primero)"),
                    numericInput(ns("xaxis"), t_("Eje X"), value = keep("xaxis", 1), min = 1, step = 1, width = "75px")),
                div(title = t_("Factor del eje vertical (2 = el segundo)"),
                    numericInput(ns("yaxis"), t_("Eje Y"), value = keep("yaxis", 2), min = 1, step = 1, width = "75px")),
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
                t_("también "), tags$code("auto, 2:6"), t_(". Con varios, el último colorea el gráfico. 0 = sin conglomerados."))),
            if ("clusters" %in% o) tagList(
              checkboxGroupInput(ns("clusters"), t_("Otros métodos de conglomerados (opcional)"),
                choices = t_n(cluster_methods), selected = keep("clusters", NULL)),
              conditionalPanel("input.clusters && (input.clusters.indexOf('pam') >= 0 || input.clusters.indexOf('hclust') >= 0)", ns = ns,
                checkboxInput(ns("force_clusters"), t_("Calcular PAM y jerárquico aunque haya más de 5000 casos (lento y con mucha memoria)"),
                              value = keep("force_clusters", FALSE))),
              p(class = "c-hint", style = "margin-top:-8px",
                t_("El color y la columna «Grupos» salen siempre de K-medias sobre los factores. Cada método marcado añade otra columna de grupos para compararlos. "),
                t_("Con «auto» se calculan para el número de grupos que se elija. No se aplican con 0 o 1 grupo."))))),
        # Nube de puntos: qué se dibuja además de los casos y cuántos puntos
        if ("biplot" %in% o) bslib::accordion(open = FALSE, class = "mb-3",
          bslib::accordion_panel(t_("Qué se dibuja"),
            checkboxInput(ns("biplot_act"), t_("Dibujar las variables activas"), value = keep("biplot_act", TRUE)),
            checkboxInput(ns("biplot_pas"), t_("Dibujar las variables pasivas"), value = keep("biplot_pas", FALSE)),
            conditionalPanel("input.biplot_act || input.biplot_pas", ns = ns,
              checkboxInput(ns("biplot_fit"), t_("Solo las que se ven bien en el plano"), value = keep("biplot_fit", FALSE))),
            p(class = "c-hint", style = "margin-top:-8px",
              t_("Cada categoría sale como un punto y cada variable numérica como una flecha. En el gráfico, el botón «Vectores» las quita y las pone.")),
            numericInput(ns("maxn"), t_("Máximo de puntos a representar"), value = keep("maxn", 2000), min = 1, step = 500),
            p(class = "c-hint", style = "margin-top:-8px",
              t_("Si hay más casos, se dibuja una muestra al azar de este tamaño. Súbelo para verlos todos (con muchos miles de puntos, el gráfico irá más lento).")))),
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
        sliderInput(ns("cex"), t_("Tamaño del texto"), min = 0.6, max = 2, value = keep("cex", 1), step = 0.1),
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
      compact(list(type = t, vars = input$vars, dep = if (t == "regresion") input$dep,
           ftype = if (t == "factorial") input$f_type,
           passive = if (t == "factorial") setdiff(input$passive, input$vars),
           weight = input$weight, title = input$title, note = input$note, cex = input$cex,
           sep = if (t == "multiple") input$sep, cross = if (t == "multiple") input$cross,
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
           force_clusters = if ("clusters" %in% o && isTRUE(input$force_clusters)) TRUE,
           axes = val("axes", c(input$axes, if (identical(input$f_type, "pca")) input$rot)),
           procrustes = if ("axes" %in% o && length(c(input$axes, input$rot)) && isTRUE(input$procrustes)) TRUE,
           align = if ("axes" %in% o && isTRUE(input$procrustes) && nzchar(input$align %||% "")) input$align,
           xaxis = if ("axes" %in% o && isTRUE(input$xaxis != 1)) input$xaxis,
           yaxis = if ("axes" %in% o && isTRUE(input$yaxis != 2)) input$yaxis,
           nfactors = if ("axes" %in% o && isTRUE(input$nfactors != 2)) input$nfactors,
           scale_axes = if ("axes" %in% o && isFALSE(input$scale_axes)) FALSE,
           name = if (t == "evolucion") input$t_name, start = if (t == "evolucion") input$t_start,
           end = if (t == "evolucion") input$t_end, group = if (t == "evolucion") input$t_group,
           info = if (t == "evolucion") input$t_info, model = if (t == "trayectorias") input$model,
           order = if ("order" %in% o) as.integer(input$order %||% 2)))
    })

    observeEvent(input$go, {
      s <- spec()
      d <- data()
      if (!nzchar(s$title %||% "")) { s$title <- default_net_title(d, s); s$auto_title <- TRUE }
      current$error <- NULL
      res <- withProgress(message = t_("Calculando la red…"), value = 0.3, tryCatch({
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
        om <- net_clusters_omitidos(res$net, s)
        falta <- paquetes_que_faltan(om)
        if (length(falta)) showNotification(type = "warning", duration = 15,
          paste0(t_("No se han calculado: "), paste(t_(names(cluster_methods)[match(om, cluster_methods)]), collapse="; "),
                 t_(". Faltan paquetes de R: "), paste(falta, collapse = ", "), "."))
        else if (length(om)) showNotification(type = "warning", duration = 15,
          paste0(t_("No se han calculado: "), paste(t_(names(cluster_methods)[match(om, cluster_methods)]), collapse="; "),
                 t_(". Suele deberse a que hay más de 5000 casos: PAM y el jerárquico necesitan todas las distancias "),
                 t_("entre casos y tardarían demasiado. K-medias sí se calcula con cualquier número de casos. "),
                 t_("Puedes forzarlos marcando «Calcular PAM y jerárquico aunque haya más de 5000 casos».")))
      }
      current$net <- res$net; current$html <- res$html; current$spec <- s; current$title <- s$title
      current$datos <- if (identical(s$type, "factorial")) columnas_nube(d, s)
      copia <- save_html_copy(res$html, s$title)
      if (!is.null(copia)) showNotification(paste(t_("Red guardada también en"), file.path(basename(dirname(copia)), basename(copia))),
                                            type = "message", duration = 4)
    })

    output$net_title <- renderText(current$title %||% t_("Red"))
    output$net_info <- renderText({
      if (is.null(current$net)) return(t_("Elige el tipo de análisis y las variables, y pulsa «Crear red»."))
      sm <- net_summary(current$net)
      if (current$spec$type == "factorial") {
        return(paste0(t_("Nube de puntos (factorial) · "), fmt_int(sm$nodes), t_(" puntos")))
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
        actionButton(ns("fullscreen"), t_("Pantalla completa"), class = "btn-light-c"),
        downloadButton(ns("dl_html"), t_("Descargar HTML"), class = "btn-light-c", icon = NULL),
        actionButton(ns("show_code"), t_("Código R"), class = "btn-light-c"),
        if (identical(current$spec$type, "factorial") && ctx$can_edit())
          actionButton(ns("guardar"), t_("Guardar en los datos…"), class = "btn-light-c"),
        actionButton(ns("add"), t_("+ Añadir al informe"), class = "btn-primary"))
    })

    output$net_view <- renderUI({
      if (!is.null(current$error)) {
        return(div(class = "c-empty", tags$h3(t_("No se ha podido crear la red")), div(class = "c-msg-error", current$error)))
      }
      if (is.null(current$html)) {
        return(div(class = "c-empty", HTML(as.character(net_placeholder_svg())),
                   p(t_("Aquí aparecerá la red interactiva."))))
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
        save_result(ctx$proj$dir, "tabla", titulo, obj, png = png, source = "Análisis", data_hash = recipe_hash(ctx$proj$recipe))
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
    columnas_nube <- function(d, s) as.data.frame(d)[intersect(unique(c(s$vars, s$passive, s$weight)), names(d))]
    opciones_guardar <- reactiveVal(NULL)
    observeEvent(input$guardar, {
      req(current$net)
      d <- data()
      # si las variables de la nube han cambiado desde que se creó, lo guardado no sería lo que se ve
      if (!identical(columnas_nube(d, current$spec), current$datos))
        return(showNotification(t_("Los datos han cambiado desde que se creó la nube: pulsa «Crear red» otra vez."), type = "warning"))
      o <- puntuaciones_opciones(d, current$net, current$spec)
      req(o)
      opciones_guardar(o)
      filas <- function(clases) lapply(which(o$clase %in% clases), function(k) div(class = "row g-2 align-items-center",
        div(class = "col-7", checkboxInput(ns(paste0("gu_si_", k)), o$etiqueta[k], value = o$marcado[k])),
        div(class = "col-5", textInput(ns(paste0("gu_nom_", k)), NULL, value = o$nombre[k], width = "100%"))))
      showModal(modalDialog(title = t_("Guardar en los datos"), size = "l", easyClose = TRUE,
        p(class = "c-hint", t_("Cada marca crea una variable, con el nombre de la derecha. Sirven en Tablas y en Análisis, y el paso se puede quitar del historial.")),
        tags$h3(style = "font-size:15px", t_("Puntuaciones")), filas(c("factor", "rotado")),
        if (any(o$clase == "grupo")) tagList(tags$h3(style = "font-size:15px", t_("Conglomerados")), filas("grupo")),
        p(class = "c-hint", paste0(t_("Se calculan con todos los casos del análisis. Se agrupan en «Puntuaciones» y «Conglomerados»."),
                                   " ", t_("Si luego añades casos con respuestas que aún no había, quedarán sin valor."))),
        footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("guardar_ok"), t_("Guardar"), class = "btn-primary"))))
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
      showNotification(t_("Guardadas %s variables. Están en Datos, en los grupos «Puntuaciones» y «Conglomerados».", length(paso$vars)),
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

    observeEvent(input$show_code, {
      req(current$spec)
      showModal(modalDialog(title = t_("Código R de esta red"), size = "l", easyClose = TRUE,
        p(class = "c-hint", t_("Para reproducirla, ejecuta primero el script de preparación de datos (botón «Código R» de la barra del proyecto).")),
        tags$pre(class = "c-code", net_code(current$spec)), footer = modalButton(t_("Cerrar"))))
    })

    observeEvent(input$add, {
      req(current$net)
      if (!ctx$can_edit()) return(showNotification("Proyecto de solo lectura.", type = "error"))
      sin_imagen <- FALSE
      withProgress(message = t_("Guardando la red y su imagen…"), value = 0.4, {
        png <- tempfile(fileext = ".png")
        r <- net_render(current$net, tempfile(fileext = ".html"), png)
        save_result(ctx$proj$dir, "red", current$title, data_hash = recipe_hash(ctx$proj$recipe),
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

net_code <- function(s) {
  q <- function(x) paste0('"', x, '"')
  if (s$type == "evolucion") {
    return(paste(c("# Evolución temporal generada con caring2 (netCoin::timeCoin)", "library(netCoin)",
      "# 'datos' es el resultado del script de preparación",
      paste0("periodos <- datos[!is.na(datos[[", q(s$start), "]]), ]"),
      paste0("timeCoin(periodos, name = ", q(s$name), ", start = ", q(s$start), ", end = ", q(s$end),
             if (nzchar(s$group %||% "")) paste0(", group = ", q(s$group)), ", language = \"es\")")), collapse = "\n"))
  }
  if (s$type == "trayectorias") {
    return(paste(c("# Modelo de ecuaciones estructurales generado con caring2 (lavaan + netCoin)",
      "library(lavaan); library(netCoin)", "# 'datos' es el resultado del script de preparación",
      "modelo <- '", s$model %||% "", "'",
      paste0("ajuste <- sem(modelo, data = datos, missing = \"ml\"",
             if (nzchar(s$weight %||% "")) paste0(", sampling.weights = ", q(s$weight), ", estimator = \"MLR\""), ")"),
      "summary(ajuste, standardized = TRUE, fit.measures = TRUE)",
      "pathCoin(ajuste, language = \"es\")  # caring2 dibuja además las variables latentes y sus indicadores"), collapse = "\n"))
  }
  fun <- c(coincidencias = "surCoin", correlaciones = "netCorr", factorial = "surScat",
           loglineal = "logCoin", regresion = "glmCoin", multiple = "allNet")[[s$type]]
  args <- compact(list(
    vars = if (length(s$vars)) paste0("c(", paste0('"', s$vars, '"', collapse = ", "), ")"),
    dep = if (length(s$dep) && any(nzchar(s$dep))) paste0("c(", paste0('"', s$dep, '"', collapse = ", "), ")"),
    weight = if (nzchar(s$weight %||% "")) paste0('"', s$weight, '"'),
    procedures = if (s$type %in% c("coincidencias", "multiple")) {
      p <- net_procedures(s)
      if (length(p) == 1) paste0('"', p, '"') else paste0("c(", paste0('"', p, '"', collapse = ", "), ")")
    },
    method = if (s$type == "correlaciones") {
      m <- cor_metodos_spec(s)
      if (length(m) == 1) paste0('"', m, '"') else paste0("c(", paste0('"', m, '"', collapse = ", "), ")")
    },
    pairwise = if (s$type == "correlaciones" && isTRUE(s$pairwise)) "TRUE",
    twotails = if (s$type == "loglineal" && isTRUE(s$twotails)) "TRUE",
    pmax = if (s$type != "factorial") as.character(net_pmax(s)),
    hide_neg = if (s$type == "regresion") if (isFALSE(s$hide_neg)) "FALSE" else "TRUE",
    isolated = if (s$type == "regresion") if (isFALSE(s$isolated)) "FALSE" else "TRUE",
    community = if (nzchar(s$community %||% "")) paste0('"', s$community, '"'),
    main = if (nzchar(s$title %||% "")) paste0('"', s$title, '"'),
    language = '"es"'
  ))
  c(paste0("# Red generada con caring2 (netCoin::", fun, ")"),
    "library(netCoin)",
    "# 'datos' es el resultado del script de preparación",
    paste0("especificacion <- list(type = \"", s$type, "\"",
           paste0(",\n  ", names(args), " = ", unlist(args), collapse = ""), ")"),
    "# caring2 traduce esta especificación en la llamada a netCoin:",
    "red <- caring2:::net_build(datos, list(",
    paste0("  type = \"", s$type, "\", vars = c(", paste0('"', s$vars, '"', collapse = ", "), ")",
           if (length(s$ftype)) paste0(", ftype = \"", s$ftype, "\""),
           if (length(s$passive)) paste0(", passive = c(", paste0('"', s$passive, '"', collapse = ", "), ")"),
           if (nzchar(s$nclusters %||% "")) paste0(", nclusters = \"", s$nclusters, "\""),
           if (length(s$clusters)) paste0(", clusters = ", if (length(s$clusters) > 1) paste0("c(", paste0('"', s$clusters, '"', collapse = ", "), ")") else paste0('"', s$clusters, '"')),
           if (isTRUE(s$force_clusters)) ", force_clusters = TRUE",
           if (length(s$axes)) paste0(", axes = ", if (length(s$axes) > 1) paste0("c(", paste0('"', s$axes, '"', collapse = ", "), ")") else paste0('"', s$axes, '"')),
           if (isTRUE(s$procrustes)) ", procrustes = TRUE",
           if (length(s$align)) paste0(", align = \"", s$align, "\""),
           if (length(s$xaxis)) paste0(", xaxis = ", s$xaxis),
           if (length(s$yaxis)) paste0(", yaxis = ", s$yaxis),
           if (length(s$nfactors)) paste0(", nfactors = ", s$nfactors),
           if (isFALSE(s$scale_axes)) ", scale_axes = FALSE",
           if (length(s$maxn) && !is.na(s$maxn)) paste0(", maxn = ", s$maxn),
           if (isTRUE(s$biplot_act)) ", biplot_act = TRUE",
           if (isTRUE(s$biplot_pas)) ", biplot_pas = TRUE",
           if (isTRUE(s$biplot_fit)) ", biplot_fit = TRUE",
           if (length(s$dep) && any(nzchar(s$dep))) paste0(", dep = c(", paste0('"', s$dep, '"', collapse = ", "), ")"),
           if (nzchar(s$weight %||% "")) paste0(", weight = \"", s$weight, "\""),
           if (s$type != "factorial") paste0(", pmax = ", as.character(net_pmax(s))),
           if (isFALSE(s$hide_neg)) ", hide_neg = FALSE",
           if (isFALSE(s$isolated)) ", isolated = FALSE",
           if (length(s$method)) paste0(", method = \"", s$method, "\""),
           if (isTRUE(s$pairwise)) ", pairwise = TRUE",
           if (nzchar(s$labels %||% "")) paste0(", labels = \"", s$labels, "\""),
           if (isTRUE(s$twotails)) ", twotails = TRUE",
           if (length(s$otros)) paste0(", otros = c(", paste0('"', unlist(s$otros), '"', collapse = ", "), ")"),
           if (nzchar(s$community %||% "")) paste0(", community = \"", s$community, "\""),
           if (length(s$layout) && any(nzchar(s$layout))) paste0(", layout = ",
             if (length(s$layout) > 1) paste0("c(", paste0('"', s$layout, '"', collapse = ", "), ")") else paste0('"', s$layout, '"')),
           "))"),
    "plot(red)  # abre la red en el navegador") |> paste(collapse = "\n")
}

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
