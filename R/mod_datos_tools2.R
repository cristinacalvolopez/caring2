# Paso 1 · Datos: más herramientas ------------------------------------------------------------------------------
# Agrupar categorías poco frecuentes, copiar categorías, crear variables por grupos, calcular pesos, aplicar los
# pasos de otro proyecto y baterías de preguntas. Se llama desde datos_tools_server(), con sus ayudas para elegir variables.

datos_tools2_server <- function(input, output, session, ctx, sel, selector_vars, vars_of, ro_msg, abrir = list()) {
  ns <- session$ns
  data <- ctx$data
  proj <- ctx$proj
  pct_txt <- function(x) fmt_pct(x, 1)
  group_adder_server(input, session, "lu_vars_grp", "lu_vars", data, function() vars_of(data(), "factor"))
  group_adder_server(input, session, "lc_vars_grp", "lc_vars", data, function() vars_of(data(), "factor"))

  # Agrupar categorías poco frecuentes -------------------------------------------------------------------------
  observeEvent(input$t_lump, {
    if (!ctx$can_edit()) return(ro_msg())
    showModal(modalDialog(title = t_("Agrupar categorías poco frecuentes"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Junta en una sola categoría («Otras») las que tienen pocos casos, para que tablas y gráficos se lean mejor. NS/NC y las demás no respuestas no se juntan.")),
      selector_vars("lu_vars", t_("Variables categóricas"), "factor", t_("Elige una o más variables")),
      group_adder_ui(ns("lu_vars_grp"), data()),
      div(class = "row g-2 align-items-end",
        div(class = "col-md-6", radioButtons(ns("lu_modo"), t_("Se juntan…"),
          t_n(c("las que no llegan a un porcentaje" = "pct", "todas menos las más frecuentes" = "top")))),
        div(class = "col-md-3", conditionalPanel("input.lu_modo == 'pct'", ns = ns,
          numericInput(ns("lu_pct"), t_("Porcentaje mínimo"), value = 5, min = 0.1, max = 50, step = 0.5))),
        div(class = "col-md-3", conditionalPanel("input.lu_modo == 'top'", ns = ns,
          numericInput(ns("lu_top"), t_("Se quedan las"), value = 8, min = 1, max = 50)))),
      div(class = "row g-2",
        div(class = "col-md-6", textInput(ns("lu_otras"), t_("Nombre de la categoría nueva"), value = t_("Otras"))),
        div(class = "col-md-6", textInput(ns("lu_suffix"), t_("Terminación del nombre nuevo"), value = "_otras"))),
      checkboxInput(ns("lu_replace"), t_("Sustituir las variables originales (si no, se crean nuevas)"), FALSE),
      uiOutput(ns("lu_preview")),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("lu_ok"), t_("Agrupar"), class = "btn-primary"))))
  })
  # categorías que se juntan en cada variable (solo si son dos o más: una sola no hace falta juntarla)
  lu_raras <- reactive({
    d <- data(); vs <- intersect(input$lu_vars, names(d))
    modo <- input$lu_modo %||% "pct"
    r <- lapply(stats::setNames(vs, vs), function(v) {
      x <- d[[v]]; lv <- levels(x); lv <- lv[!no_respuesta(lv)]
      n <- table(factor(as.character(x), levels = lv)); p <- n / max(1, sum(n))
      raras <- if (modo == "top") { k <- input$lu_top; if (is.null(k) || is.na(k)) character() else names(sort(n, decreasing = TRUE))[-seq_len(min(k, length(n)))] }
               else { m <- input$lu_pct; if (is.null(m) || is.na(m)) character() else names(p)[p < m / 100] }
      if (length(raras) >= 2) lv[lv %in% raras] else character()
    })
    r
  })
  output$lu_preview <- renderUI({
    r <- lu_raras(); d <- data(); req(length(r))
    otras <- trimws(input$lu_otras %||% ""); if (!nzchar(otras)) otras <- t_("Otras")
    tagList(lapply(names(r), function(v) {
      x <- d[[v]]
      if (!length(r[[v]])) return(div(class = "small-2 mb-1", tags$strong(v), ": ", t_("no hay dos o más categorías que juntar.")))
      n <- sum(as.character(x) %in% r[[v]]); tot <- sum(!is.na(x))
      div(class = "small-2 mb-1", tags$strong(v), ": ",
          t_("%s categorías pasan a «%s» (%s casos, %s): %s", length(r[[v]]), otras, fmt_int(n), pct_txt(n / max(1, tot)),
             paste0(paste(utils::head(r[[v]], 8), collapse = ", "), if (length(r[[v]]) > 8) ", …" else "")))
    }))
  })
  observeEvent(input$lu_ok, {
    r <- Filter(length, lu_raras())
    if (!length(input$lu_vars)) return(showNotification(t_("Elige al menos una variable."), type = "error"))
    if (!length(r)) return(showNotification(t_("En las variables elegidas no hay dos o más categorías que juntar."), type = "error"))
    otras <- trimws(input$lu_otras %||% ""); if (!nzchar(otras)) otras <- t_("Otras")
    suf <- trimws(input$lu_suffix %||% ""); if (!nzchar(suf)) suf <- "_otras"
    if (ctx$add_step(list(op = "lump", raras = r, otras = otras, suffix = suf, replace = isTRUE(input$lu_replace)))) {
      removeModal()
      showNotification(t_("Categorías agrupadas en %s variables.", length(r)), type = "message")
    }
  })

  # Copiar el orden y las etiquetas de las categorías ----------------------------------------------------------
  observeEvent(input$t_levels_copy, {
    if (!ctx$can_edit()) return(ro_msg())
    d <- data()
    showModal(modalDialog(title = t_("Copiar las categorías de una variable a otras"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Las variables elegidas toman el orden de las categorías de la variable modelo (y, si es ordinal, también lo serán). Si sus categorías no se llaman igual pero tienen los mismos códigos del archivo (1, 2, 3…), toman también sus etiquetas.")),
      selectizeInput(ns("lc_from"), t_("Variable modelo"), choices = c(stats::setNames("", ""), vars_of(d, "factor")), width = "100%",
                     options = list(placeholder = t_("Elige la variable")), selected = ""),
      selector_vars("lc_vars", t_("Variables que cambian"), "factor", t_("Elige una o más variables"), d),
      group_adder_ui(ns("lc_vars_grp"), d),
      uiOutput(ns("lc_preview")),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("lc_ok"), t_("Copiar"), class = "btn-primary"))))
  })
  lc_estado <- reactive({
    d <- data(); m <- input$lc_from
    req(isTRUE(m %in% names(d)))
    vs <- setdiff(intersect(input$lc_vars, names(d)), m)
    vapply(stats::setNames(vs, vs), function(v) {
      x <- d[[v]]
      if (setequal(levels(x), levels(d[[m]]))) "orden" else if (!is.null(copiar_categorias(x, d[[m]]))) "codigos" else "no"
    }, "")
  })
  output$lc_preview <- renderUI({
    e <- lc_estado(); req(length(e))
    txt <- c(orden = t_("toma el orden"), codigos = t_("toma las etiquetas y el orden (por códigos)"),
             no = t_("no se puede: tiene otras categorías y otros códigos"))
    tags$ul(class = "small-2", lapply(names(e), function(v) tags$li(class = if (e[[v]] == "no") "c-fuera", tags$code(v), " · ", txt[[e[[v]]]])))
  })
  observeEvent(input$lc_ok, {
    e <- tryCatch(lc_estado(), error = function(e) character())
    if (!length(e)) return(showNotification(t_("Elige la variable modelo y las que cambian."), type = "error"))
    vs <- names(e)[e != "no"]
    if (!length(vs)) return(showNotification(t_("Ninguna de las elegidas tiene las mismas categorías ni los mismos códigos que la modelo."), type = "error"))
    if (ctx$add_step(list(op = "levels_copy", from = input$lc_from, vars = vs))) {
      removeModal()
      showNotification(t_("Categorías copiadas a %s variables.", length(vs)), type = "message")
    }
  })

  # Crear variables por grupos ---------------------------------------------------------------------------------
  ag_stats <- c("Media" = "media", "Mediana" = "mediana", "Suma" = "suma", "Mínimo" = "minimo", "Máximo" = "maximo",
                "Número de casos del grupo" = "n", "% de una categoría" = "pct")
  observeEvent(input$t_aggregate, {
    if (!ctx$can_edit()) return(ro_msg())
    d <- data()
    showModal(modalDialog(title = t_("Crear una variable por grupos"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Pone a cada caso un dato de su grupo: la media de ingresos de su región, el número de casos de su hogar, el % de mujeres de su municipio… Sirve para comparar a cada persona con su entorno.")),
      div(class = "row g-2",
        div(class = "col-md-6", selectizeInput(ns("ag_by"), t_("Grupos (una o más variables categóricas)"), choices = vars_of(d, "factor"),
                                               multiple = TRUE, width = "100%", options = opciones_ordenadas(t_("Elige los grupos")))),
        div(class = "col-md-6", selectizeInput(ns("ag_var"), t_("Variable"), choices = c(stats::setNames("", ""), vars_of(d, "scale")), width = "100%",
                                               options = list(placeholder = t_("Elige la variable")), selected = ""))),
      radioButtons(ns("ag_stat"), t_("Dato del grupo"), t_n(ag_stats), inline = TRUE),
      conditionalPanel("input.ag_stat == 'pct'", ns = ns, uiOutput(ns("ag_cat_ui"))),
      div(class = "row g-2",
        div(class = "col-md-4", selectInput(ns("ag_peso"), t_("Ponderar por"), c(stats::setNames("", t_("Sin ponderar")), numeric_vars(d)))),
        div(class = "col-md-4", textInput(ns("ag_name"), t_("Nombre"))),
        div(class = "col-md-4", textInput(ns("ag_label"), t_("Etiqueta (opcional)")))),
      p(class = "c-hint", t_("Con peso se ponderan la media, la suma, el número de casos y el %; la mediana, el mínimo y el máximo, no.")),
      uiOutput(ns("ag_preview")),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("ag_ok"), t_("Crear variable"), class = "btn-primary"))))
  })
  output$ag_cat_ui <- renderUI({
    d <- data(); v <- input$ag_var
    if (!isTRUE(v %in% names(d)) || !is.factor(d[[v]])) return(p(class = "c-msg-warn", t_("El % de una categoría necesita una variable categórica.")))
    selectizeInput(ns("ag_cat"), t_("Categoría"), levels(d[[v]]), multiple = TRUE, selected = levels(d[[v]])[1], width = "100%")
  })
  ag_paso <- reactive({
    d <- data(); by <- intersect(input$ag_by, names(d)); v <- input$ag_var
    req(length(by), isTRUE(v %in% names(d)))
    st <- input$ag_stat %||% "media"
    if (st == "pct") req(length(input$ag_cat))
    w <- input$ag_peso; if (!nzchar(w %||% "")) w <- NULL
    nombre <- trimws(input$ag_name %||% "")
    compact(list(op = "aggregate", to = nombre, var = v, by = by, stat = st,
                 categoria = if (st == "pct") input$ag_cat, peso = w, label = trimws(input$ag_label %||% "")))
  })
  # nombre y etiqueta propuestos: ingresos_media_region · «Media de Ingresos por Región»
  ag_ultima <- new.env(); ag_ultima$name <- ""; ag_ultima$label <- ""
  observe({
    d <- data(); by <- intersect(input$ag_by, names(d)); v <- input$ag_var; st <- input$ag_stat %||% "media"
    req(length(by), isTRUE(v %in% names(d)))
    nm <- nombre_libre(paste0(if (st == "n") "n" else paste0(v, "_", st), "_", paste(by, collapse = "_")), names(d))
    et <- paste0(if (st == "n") t_("Número de casos") else paste(t_(names(ag_stats)[ag_stats == st]), t_("de"), var_label(d, v)),
                 " ", t_("por"), " ", paste(vapply(by, function(b) var_label(d, b), ""), collapse = " × "))
    if (st == "pct" && length(input$ag_cat)) et <- paste0("% ", paste(input$ag_cat, collapse = ", "), " ", t_("por"), " ",
                                                            paste(vapply(by, function(b) var_label(d, b), ""), collapse = " × "))
    if (trimws(isolate(input$ag_name) %||% "") %in% c("", ag_ultima$name)) { updateTextInput(session, "ag_name", value = nm); ag_ultima$name <- nm }
    if (trimws(isolate(input$ag_label) %||% "") %in% c("", ag_ultima$label)) { updateTextInput(session, "ag_label", value = et); ag_ultima$label <- et }
  })
  output$ag_preview <- renderUI({
    s <- ag_paso(); d <- data()
    tmp <- nombre_libre("vista_previa", names(d))
    r <- tryCatch(apply_step(d, utils::modifyList(s, list(to = tmp))), error = function(e) e)
    if (inherits(r, "error")) return(div(class = "c-msg-error", error_es(r)))
    k <- clave_grupo(d, s$by)
    g <- sort(unique(stats::na.omit(k)))
    val <- vapply(g, function(x) r[[tmp]][which(k == x)[1]], numeric(1))
    tab <- data.frame(a = utils::head(g, 12), b = fmt_num(utils::head(val, 12), if (s$stat == "n") 0 else 2), check.names = FALSE)
    names(tab) <- c(t_("Grupo"), t_("Valor"))
    tagList(tags$strong(t_("Valor de cada grupo")), html_table(tab),
            if (length(g) > 12) p(class = "c-hint", t_("… y %s grupos más.", length(g) - 12)))
  })
  observeEvent(input$ag_ok, {
    s <- tryCatch(ag_paso(), error = function(e) NULL)
    if (is.null(s)) return(showNotification(t_("Elige los grupos y la variable."), type = "error"))
    if (!nzchar(s$to)) return(showNotification(t_("Escribe el nombre de la variable."), type = "error"))
    if (ctx$add_step(s)) { removeModal(); sel(s$to) }
  })

  # Calcular pesos ---------------------------------------------------------------------------------------------
  pw_tipos <- c("Post-estratificación: una variable o el cruce de varias" = "post",
                "Calibración por marginales (raking): varias variables a la vez" = "rake",
                "Ajustar un peso que ya existe (media 1 o total de población)" = "escala")
  observeEvent(input$t_weights, {
    if (!ctx$can_edit()) return(ro_msg())
    d <- data()
    showModal(modalDialog(title = t_("Calcular pesos"), size = "xl", easyClose = FALSE,
      p(class = "c-hint", t_("Crea una variable de peso para que la muestra reproduzca la población (por ejemplo, su distribución por sexo, edad o región). Después, elígela en «Ponderar por» al analizar.")),
      radioButtons(ns("pw_tipo"), t_("Tipo"), t_n(pw_tipos)),
      uiOutput(ns("pw_tipo_hint")),
      conditionalPanel("input.pw_tipo != 'escala'", ns = ns,
        selectizeInput(ns("pw_vars"), t_("Variables de ajuste (categóricas)"), choices = vars_of(d, "factor"), multiple = TRUE,
                       width = "100%", options = opciones_ordenadas(t_("Elige una o más variables"))),
        uiOutput(ns("pw_targets"))),
      div(class = "row g-2",
        div(class = "col-md-4", selectInput(ns("pw_inicial"), t_("Peso de partida (opcional)"),
                                            c(stats::setNames("", t_("Ninguno")), numeric_vars(d)))),
        div(class = "col-md-4", numericInput(ns("pw_total"), t_("Que sumen (opcional: tamaño de la población)"), value = NA, min = 1)),
        div(class = "col-md-4", checkboxInput(ns("pw_trim"), t_("Recortar los pesos extremos"), FALSE),
            conditionalPanel("input.pw_trim", ns = ns, div(class = "row g-1",
              div(class = "col-6", numericInput(ns("pw_tmin"), t_("Mínimo (× media)"), value = 0.3, min = 0.01, step = 0.1)),
              div(class = "col-6", numericInput(ns("pw_tmax"), t_("Máximo (× media)"), value = 3, min = 1, step = 0.5)))))),
      div(class = "row g-2",
        div(class = "col-md-4", textInput(ns("pw_name"), t_("Nombre"), value = nombre_libre("peso", names(d)))),
        div(class = "col-md-8", textInput(ns("pw_label"), t_("Etiqueta (opcional)"), value = t_("Peso")))),
      uiOutput(ns("pw_preview")),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("pw_ok"), t_("Crear el peso"), class = "btn-primary"))))
  })
  output$pw_tipo_hint <- renderUI(p(class = "c-hint", t_(switch(input$pw_tipo %||% "post",
    post = "Cada casilla (una categoría, o una combinación de categorías si eliges varias variables) pesa lo que pesa en la población. Necesitas los porcentajes de cada casilla.",
    rake = "Ajusta a la vez varias distribuciones por separado (sexo, edad, región…), repitiendo los ajustes hasta que todas cuadran. Basta con los porcentajes de cada variable.",
    escala = "Reescala un peso del archivo: con media 1 (la muestra pesa lo que mide) o para que sume el tamaño de la población (factor de elevación)."))))
  # Bloques de objetivos: uno con el cruce (post-estratificación) o uno por variable (raking)
  pw_bloques <- reactive({
    d <- data(); vs <- intersect(input$pw_vars, names(d))
    if (!length(vs) || identical(input$pw_tipo, "escala")) return(list())
    grupos <- if (identical(input$pw_tipo, "rake")) as.list(vs) else list(vs)
    lapply(grupos, function(g) {
      niv <- do.call(expand.grid, c(lapply(rev(g), function(v) levels(d[[v]])), stringsAsFactors = FALSE))
      cats <- if (ncol(niv)) do.call(paste, c(rev(as.list(niv)), sep = " × ")) else character()
      k <- clave_grupo(d, g)
      cats <- cats[cats %in% k]
      n <- vapply(cats, function(c) sum(k == c, na.rm = TRUE), numeric(1))
      list(vars = g, cats = cats, muestra = n / sum(n))
    })
  })
  output$pw_targets <- renderUI({
    b <- pw_bloques(); req(length(b))
    if (any(vapply(b, function(x) length(x$cats), 1) > 60)) return(div(class = "c-msg-warn", t_("Demasiadas casillas: usa menos variables o la calibración por marginales.")))
    div(class = "row g-3", lapply(seq_along(b), function(j) {
      x <- b[[j]]
      div(class = if (length(b) > 1) "col-md-6" else "col-12",
        div(class = "c-card c-card-pad",
          div(class = "d-flex justify-content-between align-items-center mb-1",
            tags$strong(paste(x$vars, collapse = " × ")),
            span(class = "small-2",
              tags$a(href = "#", onclick = sprintf("event.preventDefault(); Shiny.setInputValue('%s', {j: %d, k: 'igual'}, {priority: 'event'})", ns("pw_fill"), j), t_("partes iguales")),
              " · ",
              tags$a(href = "#", onclick = sprintf("event.preventDefault(); Shiny.setInputValue('%s', {j: %d, k: 'muestra'}, {priority: 'event'})", ns("pw_fill"), j), t_("como la muestra")))),
          tags$table(class = "table table-sm align-middle mb-0",
            tags$thead(tags$tr(tags$th(t_("Categoría")), tags$th(class = "text-end", t_("Muestra")), tags$th(t_("Población (%)")))),
            tags$tbody(lapply(seq_along(x$cats), function(k) tags$tr(
              tags$td(x$cats[k]), tags$td(class = "text-end", pct_txt(x$muestra[k])),
              tags$td(numericInput(ns(paste0("pw_t_", j, "_", k)), NULL, value = round(100 * x$muestra[k], 1), min = 0, step = 0.1, width = "110px")))))),
          uiOutput(ns(paste0("pw_suma_", j)))))
    }))
  })
  observeEvent(input$pw_fill, {
    b <- pw_bloques(); j <- as.integer(input$pw_fill$j); req(j >= 1, j <= length(b))
    x <- b[[j]]
    v <- if (identical(input$pw_fill$k, "igual")) rep(round(100 / length(x$cats), 2), length(x$cats)) else round(100 * x$muestra, 1)
    for (k in seq_along(x$cats)) updateNumericInput(session, paste0("pw_t_", j, "_", k), value = v[k])
  })
  for (j in 1:8) local({
    jj <- j
    output[[paste0("pw_suma_", jj)]] <- renderUI({
      b <- pw_bloques(); req(jj <= length(b))
      v <- vapply(seq_along(b[[jj]]$cats), function(k) input[[paste0("pw_t_", jj, "_", k)]] %||% NA_real_, numeric(1))
      s <- sum(v, na.rm = TRUE)
      if (anyNA(v)) div(class = "c-msg-warn mt-1", t_("Falta algún porcentaje."))
      else if (abs(s - 100) > 0.05) div(class = "c-msg-warn mt-1", t_("Suman %s, no 100: se reparten en proporción.", fmt_num(s, 1)))
      else div(class = "c-hint mt-1", t_("Suman 100."))
    })
  })
  pw_paso <- reactive({
    d <- data(); tipo <- input$pw_tipo %||% "post"
    ini <- input$pw_inicial; if (!nzchar(ini %||% "")) ini <- NULL
    obj <- lapply(seq_along(pw_bloques()), function(j) {
      x <- pw_bloques()[[j]]
      v <- vapply(seq_along(x$cats), function(k) input[[paste0("pw_t_", j, "_", k)]] %||% NA_real_, numeric(1))
      list(vars = x$vars, p = stats::setNames(v / 100, x$cats))
    })
    if (tipo == "escala") obj <- list()
    tot <- input$pw_total
    compact(list(op = "weights", to = trimws(input$pw_name %||% ""), objetivos = obj, inicial = ini,
                 recorte = if (isTRUE(input$pw_trim)) c(input$pw_tmin, input$pw_tmax),
                 total = if (!is.null(tot) && !is.na(tot)) tot, label = trimws(input$pw_label %||% "")))
  })
  output$pw_preview <- renderUI({
    s <- pw_paso(); d <- data()
    if (identical(input$pw_tipo, "escala") && is.null(s$inicial)) return(p(class = "c-hint", t_("Elige el peso que quieres ajustar.")))
    if (!identical(input$pw_tipo, "escala") && !length(s$objetivos)) return(p(class = "c-hint", t_("Elige las variables de ajuste y escribe los porcentajes de la población.")))
    w <- tryCatch({
      obj <- if (length(s$objetivos)) objetivos_pesos(d, s$objetivos) else list()
      calcular_pesos(d, obj, inicial = if (!is.null(s$inicial)) d[[s$inicial]], recorte = unlist(s$recorte), total = s$total)
    }, error = function(e) e)
    if (inherits(w, "error")) return(div(class = "c-msg-error", error_es(w)))
    n_ef <- sum(w)^2 / sum(w^2)                    # tamaño efectivo (Kish): no depende de la escala de los pesos
    comprobacion <- lapply(s$objetivos, function(o) {
      k <- clave_grupo(d, o$vars); p <- unlist(o$p); p <- p / sum(p)
      dentro <- !is.na(k) & k %in% names(p)
      data.frame(check.names = FALSE, a = names(p),
                 b = vapply(names(p), function(c) pct_txt(mean(k[dentro] == c)), ""),
                 c = vapply(names(p), function(c) pct_txt(p[[c]]), ""),
                 e = vapply(names(p), function(c) pct_txt(sum(w[dentro & k == c]) / sum(w[dentro])), ""))
    })
    tagList(
      div(class = "c-stats mt-2", t_("Pesos de %s a %s (media %s). Tamaño efectivo de la muestra: %s de %s casos (%s): es lo que «vale» la muestra ponderada.",
          fmt_num(min(w), 2), fmt_num(max(w), 2), fmt_num(mean(w), 2), fmt_int(round(n_ef)), fmt_int(nrow(d)), pct_txt(n_ef / nrow(d)))),
      if (max(w) / max(min(w[w > 0]), 1e-9) > 20) div(class = "c-msg-warn mt-2", t_("Hay pesos muy distintos entre sí: algunas casillas tienen muy pocos casos. Puedes recortar los pesos extremos o usar menos variables.")),
      if (length(comprobacion)) div(class = "row g-2 mt-1", lapply(seq_along(comprobacion), function(j) {
        tb <- comprobacion[[j]]
        names(tb) <- c(paste(s$objetivos[[j]]$vars, collapse = " × "), t_("Muestra"), t_("Población"), t_("Ponderada"))
        div(class = if (length(comprobacion) > 1) "col-md-6" else "col-12", html_table(tb))
      })))
  })
  observeEvent(input$pw_ok, {
    s <- pw_paso()
    if (!nzchar(s$to)) return(showNotification(t_("Escribe el nombre del peso."), type = "error"))
    if (identical(input$pw_tipo, "escala") && is.null(s$inicial)) return(showNotification(t_("Elige el peso que quieres ajustar."), type = "error"))
    if (!identical(input$pw_tipo, "escala") && !length(s$objetivos)) return(showNotification(t_("Elige al menos una variable de ajuste."), type = "error"))
    if (ctx$add_step(s)) {
      removeModal()
      showNotification(t_("Peso «%s» creado. Elígelo en «Ponderar por» al analizar.", s$to), type = "message", duration = 8)
      sel(s$to)
    }
  })

  # Aplicar los pasos de otro proyecto -------------------------------------------------------------------------
  ap_otros <- function() {
    ps <- tryCatch(list_projects(ctx$con, ctx$state$user$id), error = function(e) NULL)
    if (is.null(ps) || !nrow(ps)) return(character())
    ps <- ps[ps$id != proj$id, , drop = FALSE]
    fecha <- tryCatch(format(as.Date(substr(as.character(ps$modificado), 1, 10)), "%d/%m/%Y"), error = function(e) "")
    stats::setNames(ps$id, paste0(ps$nombre, ifelse(nzchar(fecha) & !is.na(fecha), paste0(" · ", fecha), "")))   # dos con el mismo nombre
  }
  ap_origen <- reactiveVal(NULL)
  observeEvent(input$t_apply_recipe, {
    if (!ctx$can_edit()) return(ro_msg())
    ap_origen(NULL)
    otros <- ap_otros()
    showModal(modalDialog(title = t_("Aplicar los pasos de otro proyecto"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Repite aquí lo que hiciste en otro proyecto (recodificaciones, índices, perdidos, etiquetas…), por ejemplo con otra oleada de la misma encuesta. Cada paso se comprueba antes: solo se aplica si las variables que usa existen aquí con el mismo tipo y las mismas categorías. Los pasos aplicados se añaden al historial y se pueden quitar.")),
      p(class = "c-hint", t_("Para pasárselos a otra persona sin compartir el proyecto, guárdalos con «Guardar los pasos» en el historial y que ella elija aquí ese archivo.")),
      radioButtons(ns("ap_fuente"), t_("Los pasos están en…"), t_n(c("otro de mis proyectos" = "proyecto",
                   "un archivo de pasos (.json, guardado desde el historial)" = "archivo")), inline = TRUE),
      conditionalPanel("input.ap_fuente == 'proyecto'", ns = ns,
        if (!length(otros)) div(class = "c-msg-warn", t_("No tienes otros proyectos."))
        else selectizeInput(ns("ap_proj"), t_("Proyecto"), c(stats::setNames("", ""), otros), selected = "", width = "100%",
                            options = list(placeholder = t_("Elige el proyecto")))),
      conditionalPanel("input.ap_fuente == 'archivo'", ns = ns,
        fileInput(ns("ap_file"), t_("Archivo de pasos"), accept = ".json", width = "100%", buttonLabel = t_("Elegir…"))),
      uiOutput(ns("ap_body")),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("ap_ok"), t_("Aplicar los pasos que se pueden"), class = "btn-primary"))))
  })
  observeEvent(input$ap_proj, {
    pid <- input$ap_proj; req(nzchar(pid %||% ""))
    if (is.null(project_access(ctx$con, ctx$state$user$id, pid))) return(showNotification(t_("No tienes acceso a este proyecto."), type = "error"))
    r <- tryCatch(withProgress(message = t_("Comprobando los pasos…"), value = 0.5, {
      dir <- project_path(ctx$con, pid)
      receta <- read_recipe(dir)
      if (!length(receta)) list(vacia = TRUE)
      else pasos_compatibles(data(), receta, requisitos_receta(read_any_app(project_original(dir)), receta, dir))
    }), error = function(e) e)
    if (inherits(r, "error")) { notify_error(r); return(ap_origen(NULL)) }
    ap_origen(r)
  })
  observeEvent(input$ap_file, {
    f <- input$ap_file; req(f)
    r <- tryCatch({
      x <- leer_paquete_pasos(f$datapath)
      if (!length(x$pasos)) list(vacia = TRUE) else c(pasos_compatibles(data(), x$pasos, x$requisitos), list(de = x$proyecto))
    }, error = function(e) e)
    if (inherits(r, "error")) { notify_error(r); return(ap_origen(NULL)) }
    ap_origen(r)
  })
  output$ap_body <- renderUI({
    r <- ap_origen(); req(r)
    if (isTRUE(r$vacia)) return(div(class = "c-msg-warn", t_("No hay pasos que aplicar.")))
    n_ok <- length(r$aplicables); n <- length(r$pasos)
    tagList(
      div(class = if (n_ok == n) "c-stats mb-2" else if (n_ok) "c-msg-warn mb-2" else "c-msg-error mb-2",
          t_("Se pueden aplicar %s de %s pasos.", n_ok, n)),
      tags$ol(class = "small-2 c-pasos-ap", lapply(r$pasos, function(x) tags$li(
        span(`aria-hidden` = "true", if (x$ok) "✓ " else "✗ "), x$etiqueta,
        if (!x$ok) span(class = "c-fuera", paste0(" — ", x$motivo))))))
  })
  observeEvent(input$ap_ok, {
    r <- ap_origen()
    if (is.null(r) || isTRUE(r$vacia)) return(showNotification(t_("Elige un proyecto o un archivo con pasos."), type = "error"))
    if (!length(r$aplicables)) return(showNotification(t_("Ningún paso se puede aplicar a estos datos."), type = "error"))
    nueva <- c(proj$recipe, r$aplicables)
    prueba <- tryCatch(apply_recipe(proj$original, nueva, proj$dir), error = function(e) e)
    if (inherits(prueba, "error")) return(notify_error(prueba))
    if (ctx$set_recipe(nueva)) {
      removeModal()
      showNotification(t_("Aplicados %s pasos de otro proyecto. Están en el historial.", length(r$aplicables)), type = "message", duration = 8)
    }
  })

  # Baterías de preguntas --------------------------------------------------------------------------------------
  baterias <- reactiveVal(list())
  observeEvent(input$t_baterias, {
    b <- detectar_baterias(data()); baterias(b)
    boton <- function(i, a, txt, clase = "btn-light-c") tags$button(type = "button", class = paste("btn btn-sm", clase),
      onclick = sprintf("caringAction('%s', %d, '%s', event)", ns("bat"), i, a), txt)
    edit <- ctx$can_edit()
    showModal(modalDialog(title = t_("Baterías de preguntas"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Grupos de tres o más preguntas que se responden con las mismas categorías y van seguidas en los datos o empiezan igual de nombre (p12_1, p12_2…). Desde aquí se puede hacer lo habitual con todas a la vez.")),
      if (!length(b)) div(class = "c-msg-warn", t_("No se han encontrado baterías: hacen falta tres o más variables categóricas con las mismas categorías."))
      else lapply(seq_along(b), function(i) {
        x <- b[[i]]; cats <- x$niveles[!no_respuesta(x$niveles)]
        div(class = "c-bat",
          tags$strong(if (nzchar(x$etiqueta)) x$etiqueta else if (nzchar(x$nombre)) x$nombre else t_("Batería %s", i)),
          span(class = "small-2", " · ", t_("%s preguntas", length(x$vars))),
          div(class = "small-2", t_("Categorías: %s", paste(cats, collapse = " · ")),
              if (!x$mismo_orden) span(class = "c-chip warn ms-1", t_("en distinto orden"))),
          div(class = "small-2 mt-1", lapply(x$vars, function(v) tagList(tags$code(v), " "))),
          if (edit) div(class = "c-bat-acc",
            if (!x$mismo_orden) boton(i, "orden", t_("Poner las categorías en el mismo orden"), "btn-primary"),
            boton(i, "indice", t_("Crear un índice")),
            boton(i, "recodificar", t_("Recodificar todas")),
            boton(i, "mr", t_("Conjunto de respuesta múltiple")),
            boton(i, "grupo", t_("Agrupar en la lista"))))
      }),
      if (length(b) && !edit) p(class = "c-hint", t_("Solo puedes consultarlas: este proyecto es de lectura.")),
      footer = modalButton(t_("Cerrar"))))
  })
  observeEvent(input$bat, {
    a <- input$bat; b <- baterias()
    i <- suppressWarnings(as.integer(a$id))
    if (is.na(i) || i < 1 || i > length(b)) return()
    if (!ctx$can_edit()) return(ro_msg())
    x <- b[[i]]; vs <- intersect(x$vars, names(data()))
    if (length(vs) < 2) return(showNotification(t_("Las variables de esta batería ya no están en los datos."), type = "error"))
    switch(a$action,
      orden = {
        if (ctx$add_step(list(op = "levels_copy", from = vs[1], vars = vs[-1]))) {
          removeModal()
          showNotification(t_("%s variables siguen ahora el orden de categorías de %s.", length(vs) - 1, vs[1]), type = "message")
        }
      },
      indice = if (is.function(abrir$indice)) abrir$indice(vs),
      recodificar = if (is.function(abrir$recode_many)) abrir$recode_many(vs),
      mr = if (is.function(session$userData$abrir_mr)) session$userData$abrir_mr(list(vars = vs)),
      grupo = if (is.function(session$userData$abrir_grupo)) session$userData$abrir_grupo(x$nombre, vs))
  })
}
