# Paso 1 · Datos: herramientas (fase 2) ---------------------------------------------------------
# Revisar problemas, recodificar varias variables, marcar perdidos en varias, invertir
# escalas, crear índices, unir otro archivo y libro de códigos. Se llama desde mod_datos_server().

# En dos columnas, para que quepa en la pantalla sin desplazarse (en una estrecha, en una: caring.css)
datos_tools_menu <- function(ns) {
  div(class = "dropdown", id = ns("tools"),
    tags$button(class = "btn btn-outline-primary dropdown-toggle", type = "button", `data-bs-toggle` = "dropdown",
                t_("Herramientas")),
    div(class = "dropdown-menu dropdown-menu-end c-menu-cols",
     tags$ul(class = "list-unstyled m-0",
      tags$li(tags$h6(class = "dropdown-header", t_("Organizar"))),
      tags$li(actionLink(ns("t_baterias"), t_("Baterías de preguntas"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_regex"), t_("Renombrar con una expresión regular"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_order"), t_("Ordenar las variables"), class = "dropdown-item")),
      tags$li(tags$hr(class = "dropdown-divider")),
      tags$li(tags$h6(class = "dropdown-header", t_("Transformar"))),
      tags$li(actionLink(ns("t_type_many"), t_("Cambiar el tipo de variables"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_missing_many"), t_("Convertir valores en perdidos"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_nalabel_many"), t_("Convertir perdidos en categoría"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_recode_many"), t_("Recodificar varias variables"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_levels_copy"), t_("Copiar las categorías de una variable a otras"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_lump"), t_("Agrupar categorías poco frecuentes"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_reverse"), t_("Invertir escalas"), class = "dropdown-item"))),
     tags$ul(class = "list-unstyled m-0",
      tags$li(tags$h6(class = "dropdown-header", t_("Crear variables"))),
      tags$li(actionLink(ns("t_index"), t_("Crear un índice (escala)"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_aggregate"), t_("Crear una variable por grupos"), class = "dropdown-item")),
      tags$li(tags$hr(class = "dropdown-divider")),
      tags$li(tags$h6(class = "dropdown-header", t_("Pesos"))),
      tags$li(actionLink(ns("t_weights"), t_("Calcular pesos"), class = "dropdown-item")),
      tags$li(tags$hr(class = "dropdown-divider")),
      tags$li(tags$h6(class = "dropdown-header", t_("Fusionar"))),
      tags$li(actionLink(ns("t_merge"), t_("Unir otro archivo (casos o variables)"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_apply_recipe"), t_("Aplicar los pasos de otro proyecto"), class = "dropdown-item")),
      tags$li(tags$hr(class = "dropdown-divider")),
      tags$li(tags$h6(class = "dropdown-header", t_("Libro de códigos"))),
      tags$li(downloadLink(ns("dl_codebook_docx"), "Word (.docx)", class = "dropdown-item")),
      tags$li(downloadLink(ns("dl_codebook_xlsx"), "Excel (.xlsx)", class = "dropdown-item")))))
}

datos_review_ui <- function(ns) {
  div(class = "c-card c-card-pad",
    div(class = "d-flex justify-content-between align-items-center flex-wrap gap-2 mb-2",
      tags$h2(t_("Revisar los datos")),
      span(class = "c-hint", t_("Posibles problemas detectados automáticamente. Ninguno se corrige sin tu permiso."))),
    uiOutput(ns("problems")))
}

datos_tools_server <- function(input, output, session, ctx, sel, marcadas = function() character()) {
  ns <- session$ns
  data <- ctx$data
  proj <- ctx$proj
  ro_msg <- function() showNotification(t_("Este proyecto es de solo lectura."), type = "error")
  vars_of <- function(d, kind, extra = NULL) {
    keep <- switch(kind,
      factor = vapply(d, is.factor, logical(1)),
      scale = vapply(d, function(x) is.factor(x) || is.numeric(x), logical(1)),
      vapply(d, function(x) TRUE, logical(1)))
    v <- names(d)[keep]
    v <- v[v %in% c(shown_vars(d, v), extra)]     # las ocultas no se ofrecen, salvo las que vengan marcadas
    stats::setNames(v, vapply(v, function(x) {
      l <- var_label(d, x); if (identical(l, x)) x else paste0(l, " (", x, ")")
    }, ""))
  }

  # El selector de varias variables de una ventana. Con variables marcadas en la lista, se abre con ellas ya puestas:
  # las que sirven en él, en el orden de los datos, y dice cuáles no.
  # `pre`: las que vienen puestas (por defecto, las marcadas en la lista; desde Baterías, las de la batería)
  selector_vars <- function(id, etiqueta, kind, placeholder = NULL, d = data(), pre = marcadas()) {
    s <- intersect(names(d), pre)
    choices <- vars_of(d, kind, s)
    fuera <- setdiff(s, choices)
    tagList(
      selectizeInput(ns(id), etiqueta, choices, selected = intersect(s, choices), multiple = TRUE, width = "100%",
                     options = opciones_ordenadas(placeholder)),
      if (length(fuera)) p(class = "c-hint c-fuera", paste0(t_("De las seleccionadas no entran, por no ser "),
        if (kind == "factor") t_("categóricas") else t_("categóricas ni numéricas"), ": ", paste(fuera, collapse = ", "), ".")))
  }

  # «Añadir las variables de un grupo» en los selectores de varias variables
  group_adder_server(input, session, "ct_vars_grp", "ct_vars", data, function() vars_of(data(), "all"))
  group_adder_server(input, session, "rm_vars_grp", "rm_vars", data, function() vars_of(data(), "factor"))
  group_adder_server(input, session, "pv_vars_grp", "pv_vars", data, function() vars_of(data(), "scale"))
  group_adder_server(input, session, "nl_vars_grp", "nl_vars", data, function() vars_of(data(), "factor"))
  group_adder_server(input, session, "rev_vars_grp", "rev_vars", data, function() vars_of(data(), "scale"))
  group_adder_server(input, session, "ix_vars_grp", "ix_vars", data, function() vars_of(data(), "scale"))

  # Revisar ------------------------------------------------------------------------------------
  problems <- reactive(data_problems(data()))
  output$problems <- renderUI({
    pr <- problems()
    if (!length(pr)) return(div(class = "c-empty", style = "padding:30px 10px",
      tags$h2(t_("Todo en orden")), p(t_("No se han encontrado casos repetidos, variables vacías ni valores sospechosos."))))
    boton <- function(i, a) {
      lab <- switch(a, dedupe = t_("Quitar repetidos"), dedupe_id = t_("Quedarse con el primero"), drop = t_("Eliminar variable"),
                    missing = t_("Marcar como perdidos"), type = t_("Convertir en categórica"), edit = t_("Revisar variable"))
      if (!ctx$can_edit() && a != "edit") return(NULL)
      tags$button(class = if (a == "edit") "btn btn-light-c btn-sm" else "btn btn-outline-primary btn-sm",
                  onclick = sprintf("caringAction('%s', '%d', '%s', event)", ns("prob_action"), i, a), lab)
    }
    icono <- function(t) switch(t, duplicados = , id_repetido = "⧉", vacia = , casi_vacia = "∅", constante = "=",
                                codigos = "?", extremos = "↕", raras = "·", texto_cat = "Aa", "!")
    tagList(
      p(class = "small-2", length(pr), if (length(pr) == 1) t_(" aviso") else t_(" avisos")),
      div(class = "c-problems", lapply(seq_along(pr), function(i) {
        x <- pr[[i]]
        div(class = "c-problem",
          span(class = "c-problem-ico", `aria-hidden` = "true", icono(x$tipo)),
          div(class = "c-problem-txt", tags$strong(x$titulo), div(class = "small-2", x$detalle)),
          div(class = "c-problem-act", boton(i, x$accion)))
      })))
  })

  observeEvent(input$prob_action, {
    a <- input$prob_action
    pr <- problems()
    i <- suppressWarnings(as.integer(a$id))
    if (is.na(i) || i < 1 || i > length(pr)) return()
    x <- pr[[i]]
    if (a$action == "edit") {
      sel(x$var)
      updateRadioButtons(session, "view", selected = t_("variables"))
      return()
    }
    if (!ctx$can_edit()) return(ro_msg())
    switch(a$action,
      dedupe = ctx$add_step(list(op = "dedupe")),
      dedupe_id = ctx$add_step(list(op = "dedupe", by = x$var)),
      drop = ctx$add_step(list(op = "drop", vars = x$var)),
      missing = ctx$add_step(list(op = "missing", var = x$var, values = x$values)),
      type = ctx$add_step(list(op = "type", var = x$var, type = "categórica")))
  })

  # Cambiar el tipo de varias -------------------------------------------------------------------
  observeEvent(input$t_type_many, {
    if (!ctx$can_edit()) return(ro_msg())
    showModal(modalDialog(title = t_("Cambiar el tipo de variables"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Cambia a la vez el tipo de las variables que elijas. Queda en el historial y se deshace quitando el paso.")),
      selector_vars("ct_vars", t_("Variables"), "all", t_("Elige una o más variables")),
      group_adder_ui(ns("ct_vars_grp"), data()),
      radioButtons(ns("ct_type"), t_("Pasarlas a"), t_n(tipos_var), selected = character(0), inline = TRUE),
      uiOutput(ns("ct_preview")),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("ct_ok"), t_("Cambiar el tipo"), class = "btn-primary"))))
  })
  # las elegidas, las que cambiarían con el tipo pedido y las que perderían valores
  ct_cambio <- reactive({
    d <- data(); vs <- intersect(input$ct_vars, names(d)); tipo <- input$ct_type
    if (!isTRUE(tipo %in% tipos_var)) return(list(vs = vs))
    cambia <- vs[vapply(vs, function(v) !identical(var_type(d[[v]]), tipo), logical(1))]
    list(vs = vs, tipo = tipo, cambia = cambia, pierden = if (length(cambia)) type_losses(d, cambia, tipo) else character())
  })
  lista_corta <- function(x) paste0(paste(utils::head(x, 8), collapse = ", "), if (length(x) > 8) ", …" else "")
  output$ct_preview <- renderUI({
    x <- ct_cambio(); d <- data()
    req(length(x$vs))
    if (is.null(x$tipo)) return(p(class = "c-hint", paste0(t_("Ahora son: "),
      lista_corta(vapply(x$vs, function(v) paste0(v, " (", t_(var_type(d[[v]])), ")"), "")), ".")))
    if (!length(x$cambia)) return(div(class = "c-msg-warn", paste0(t_("Todas las elegidas ya son de tipo "), t_(x$tipo), ".")))
    ya <- length(x$vs) - length(x$cambia)
    tagList(
      div(class = "c-stats", paste0(length(x$cambia), if (length(x$cambia) == 1) t_(" variable pasa") else t_(" variables pasan"),
                                    t_(" a "), t_(x$tipo), if (ya) paste0(" (", ya, t_(" ya lo "), if (ya == 1) t_("era)") else t_("eran)")), ".")),
      if (length(x$pierden)) div(class = "c-msg-warn mt-2", paste0(t_("En "), lista_corta(x$pierden),
                                 t_(" hay valores que no son números y quedarán como perdidos."))))
  })
  observeEvent(input$ct_ok, {
    x <- ct_cambio()
    if (!length(x$vs)) return(showNotification(t_("Elige al menos una variable."), type = "error"))
    if (is.null(x$tipo)) return(showNotification(t_("Elige a qué tipo pasan."), type = "error"))
    if (!length(x$cambia)) return(showNotification(paste0(t_("Todas las elegidas ya son de tipo "), t_(x$tipo), "."), type = "message"))
    if (ctx$add_step(list(op = "type_many", vars = x$cambia, type = x$tipo))) {
      removeModal()
      showNotification(paste0(length(x$cambia), if (length(x$cambia) == 1) t_(" variable pasa") else t_(" variables pasan"),
                              t_(" a "), t_(x$tipo), "."), type = "message")
    }
  })

  # Recodificar varias -------------------------------------------------------------------------
  observeEvent(input$t_recode_many, abrir_recode_many())
  abrir_recode_many <- function(pre = marcadas()) {
    if (!ctx$can_edit()) return(ro_msg())
    showModal(modalDialog(title = t_("Recodificar varias variables a la vez"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Aplica la misma agrupación de categorías a varias variables (por ejemplo, una batería de preguntas "),
        t_("con las mismas respuestas). Se crea una variable nueva por cada una; las originales no se tocan.")),
      selector_vars("rm_vars", t_("Variables categóricas"), "factor", t_("Elige dos o más variables"), pre = pre),
      group_adder_ui(ns("rm_vars_grp"), data()),
      uiOutput(ns("rm_body")),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("rm_ok"), t_("Crear variables"), class = "btn-primary"))))
  }
  rm_niveles <- reactive({
    d <- data(); vs <- intersect(input$rm_vars, names(d))
    req(length(vs))
    unique(unlist(lapply(vs, function(v) levels(d[[v]]))))
  })
  rm_grupos <- grupos_categorias_server(input, output, session, "rm_", rm_niveles, "rm_grupos")
  output$rm_body <- renderUI({
    d <- data(); vs <- intersect(input$rm_vars, names(d))
    req(length(vs))
    iguales <- all(vapply(vs, function(v) setequal(levels(d[[v]]), levels(d[[vs[1]]])), logical(1)))   # el orden da igual
    tagList(
      if (!iguales) div(class = "c-msg-warn mb-2", t_("Las variables no tienen exactamente las mismas categorías: se muestran todas juntas.")),
      uiOutput(ns("rm_grupos")),
      div(class = "row g-2",
        div(class = "col-md-7", radioButtons(ns("rm_others"), t_("Las categorías sin agrupar…"),
                                             t_n(c("pasan a ser perdidos" = "na", "se mantienen como están" = "keep")),
                                             selected = isolate(input$rm_others) %||% "na", inline = TRUE)),
        div(class = "col-md-5", textInput(ns("rm_suffix"), t_("Terminación del nombre nuevo"), value = isolate(input$rm_suffix) %||% "_r"))),
      uiOutput(ns("rm_preview")))
  })
  # Cómo quedarían las variables nuevas: casos de cada grupo en cada una
  output$rm_preview <- renderUI({
    d <- data(); vs <- intersect(input$rm_vars, names(d)); g <- rm_grupos()
    req(length(vs))
    if (!length(g)) return(p(class = "c-hint", t_("Arrastra las categorías a los grupos para ver cómo quedan las variables nuevas.")))
    suf <- trimws(input$rm_suffix %||% "_r"); if (!nzchar(suf)) suf <- "_r"
    nuevas <- paste0(vs, suf)
    paso <- list(op = "recode_many", vars = vs, groups = g, others = input$rm_others %||% "na", suffix = suf)
    r <- tryCatch(apply_step(d, paso), error = function(e) e)
    if (inherits(r, "error")) return(div(class = "c-msg-error", conditionMessage(r)))
    cats <- unique(unlist(lapply(nuevas, function(v) levels(r[[v]]))))
    filas <- utils::head(seq_along(vs), 8)
    tab <- data.frame(check.names = FALSE, stringsAsFactors = FALSE,
      a = nuevas[filas],
      do.call(cbind, stats::setNames(lapply(cats, function(cat) vapply(nuevas[filas], function(v) fmt_int(sum(r[[v]] == cat, na.rm = TRUE)), "")), cats)),
      b = vapply(nuevas[filas], function(v) fmt_int(sum(is.na(r[[v]]))), ""))
    names(tab)[1] <- t_("Variable nueva"); names(tab)[ncol(tab)] <- t_("Perdidos")
    tagList(tags$strong(t_("Así quedan")),
      div(style = "overflow-x:auto", html_table(tab)),
      if (length(vs) > 8) p(class = "c-hint", t_("… y %s variables más.", length(vs) - 8)))
  })
  observeEvent(input$rm_ok, {
    vs <- input$rm_vars
    if (length(vs) < 1) return(showNotification(t_("Elige al menos una variable."), type = "error"))
    groups <- rm_grupos()
    if (!length(groups)) return(showNotification(t_("Arrastra al menos una categoría a un grupo."), type = "error"))
    if (anyDuplicated(vapply(groups, `[[`, "", "name"))) return(showNotification(t_("Los grupos deben tener nombres distintos."), type = "error"))
    suf <- trimws(input$rm_suffix %||% "_r"); if (!nzchar(suf)) suf <- "_r"
    if (ctx$add_step(list(op = "recode_many", vars = vs, groups = groups, others = input$rm_others %||% "na", suffix = suf))) {
      removeModal()
      showNotification(t_("Creadas %s variables nuevas.", length(vs)), type = "message")
    }
  })

  # Convertir valores en perdidos ------------------------------------------------------------------
  observeEvent(input$t_missing_many, {
    if (!ctx$can_edit()) return(ro_msg())
    showModal(modalDialog(title = t_("Convertir valores en perdidos"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Marca los mismos valores como perdidos (No sabe, No contesta, 98, 99…) en todas las variables que elijas. "),
        t_("Los datos originales no se tocan: queda en el historial y los valores se pueden recuperar desde la pestaña "),
        tags$strong(t_("Perdidos")), t_(" de cada variable.")),
      selector_vars("pv_vars", t_("Variables (categóricas o numéricas)"), "scale", t_("Elige una o más variables")),
      group_adder_ui(ns("pv_vars_grp"), data()),
      textInput(ns("pv_values"), t_("Valores perdidos"), value = "", width = "100%",
                placeholder = t_("por ejemplo: 98, 99, NS/NC (separados por comas o punto y coma)")),
      p(class = "c-hint", t_("Los números se buscan en las variables numéricas; el texto, en las categorías de las categóricas "),
        t_("(que también puedes marcar abajo cuando eliges variables).")),
      uiOutput(ns("pv_body")),
      uiOutput(ns("pv_preview")),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("pv_ok"), t_("Marcar como perdidos"), class = "btn-primary"))))
  })
  output$pv_body <- renderUI({
    d <- data(); vs <- intersect(input$pv_vars, names(d))
    req(length(vs))
    fs <- vs[vapply(vs, function(v) is.factor(d[[v]]), logical(1))]
    nu <- setdiff(vs, fs)
    tagList(
      if (length(fs)) {
        lv <- unique(unlist(lapply(fs, function(v) levels(d[[v]]))))
        cnt <- table(unlist(lapply(fs, function(v) as.character(d[[v]]))))
        n <- as.integer(cnt[lv]); n[is.na(n)] <- 0L
        nr <- lv[no_respuesta(lv)]
        tagList(
          checkboxGroupInput(ns("pv_levels"), t_("Categorías que son no-respuesta (en las variables categóricas)"),
                             choiceNames = paste0(lv, " (", n, ")"), choiceValues = lv, selected = isolate(input$pv_levels)),
          if (length(nr)) div(class = "c-stats mb-2", t_("Parecen de no respuesta: "), tags$strong(paste(nr, collapse = ", ")), " · ",
                              actionLink(ns("pv_nr"), t_("marcarlas"))))
      },
      if (length(nu)) {
        sosp <- sort(unique(unlist(lapply(nu, function(v) suspicious_codes(d[[v]])))))
        if (length(sosp)) div(class = "c-stats mb-2", t_("Posibles códigos de no-respuesta en las numéricas: "),
                              tags$strong(paste(sosp, collapse = ", ")), " · ",
                              tags$a(href = "#", onclick = sprintf(
                                "event.preventDefault(); var i=document.getElementById('%s'); i.value='%s'; $(i).trigger('change');",
                                ns("pv_values"), paste(sosp, collapse = ", ")), t_("usar estos")))
      })
  })
  observeEvent(input$pv_nr, {
    d <- data(); fs <- Filter(function(v) is.factor(d[[v]]), intersect(input$pv_vars, names(d)))
    lv <- unique(unlist(lapply(fs, function(v) levels(d[[v]]))))
    updateCheckboxGroupInput(session, "pv_levels", selected = union(input$pv_levels, lv[no_respuesta(lv)]))
  })
  # Casos que pasarían a perdidos en cada variable con los valores elegidos
  pv_spec <- reactive({
    txt <- input$pv_values %||% ""
    toks <- trimws(strsplit(txt, "[;,]")[[1]]); toks <- toks[nzchar(toks)]
    list(levels = unique(c(as.character(input$pv_levels), toks)), codes = parse_numbers(txt))
  })
  pv_counts <- reactive({
    d <- data(); vs <- intersect(input$pv_vars, names(d))
    lev <- pv_spec()$levels; cod <- pv_spec()$codes
    vapply(stats::setNames(vs, vs), function(v) {
      x <- d[[v]]
      if (is.factor(x)) sum(as.character(x) %in% lev) else if (is.numeric(x)) sum(x %in% cod) else 0
    }, numeric(1))
  })
  output$pv_preview <- renderUI({
    n <- pv_counts()
    req(length(n), length(pv_spec()$levels) || length(pv_spec()$codes))
    if (!any(n > 0)) return(div(class = "c-msg-warn", t_("Ninguno de esos valores aparece en las variables elegidas.")))
    sin <- names(n)[n == 0]
    div(class = "c-stats", paste0(fmt_int(sum(n)), t_(" valores pasarán a perdidos en "), sum(n > 0), t_(" de "), length(n),
                                  if (length(n) == 1) t_(" variable.") else t_(" variables."),
                                  if (length(sin)) paste0(t_(" Sin cambios en: "), paste(utils::head(sin, 6), collapse = ", "),
                                                          if (length(sin) > 6) ", …", ".")))
  })
  observeEvent(input$pv_ok, {
    vs <- input$pv_vars
    if (!length(vs)) return(showNotification(t_("Elige al menos una variable."), type = "error"))
    lev <- pv_spec()$levels; cod <- pv_spec()$codes
    if (!length(lev) && !length(cod)) return(showNotification(t_("Elige al menos un valor."), type = "error"))
    n <- pv_counts()
    if (!any(n > 0)) return(showNotification(t_("Ninguno de esos valores aparece en las variables elegidas: no hay nada que marcar."),
                                             type = "error", duration = 8))
    if (ctx$add_step(list(op = "missing_many", vars = vs, levels = lev, codes = cod))) {
      removeModal()
      showNotification(paste0(fmt_int(sum(n)), t_(" valores marcados como perdidos en "), sum(n > 0),
                              if (sum(n > 0) == 1) t_(" variable.") else t_(" variables.")), type = "message", duration = 8)
    }
  })

  # Convertir perdidos en categoría ---------------------------------------------------------------
  # Los perdidos de las variables categóricas pasan a ser una categoría más, que sale en las tablas.
  nl_con_perdidos <- function(d) {
    fs <- unname(vars_of(d, "factor"))
    fs[vapply(fs, function(v) anyNA(d[[v]]), logical(1))]
  }
  observeEvent(input$t_nalabel_many, {
    if (!ctx$can_edit()) return(ro_msg())
    d <- data(); con <- nl_con_perdidos(d)
    showModal(modalDialog(title = t_("Convertir perdidos en categoría"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Los casos perdidos de las variables que elijas pasan a ser una categoría más (NS/NC, por ejemplo) "),
        t_("y salen en las tablas. Sirve para los perdidos que ya vienen en el archivo. Los datos originales no se tocan: queda en "),
        t_("el historial y se deshace quitando el paso.")),
      selector_vars("nl_vars", t_("Variables categóricas"), "factor", t_("Elige una o más variables"), d),
      div(class = "mb-2",
        if (length(con)) actionLink(ns("nl_all"), t_("Elegir las %s variables que tienen perdidos", length(con)))
        else span(class = "c-hint", t_("Ninguna variable categórica tiene casos perdidos."))),
      group_adder_ui(ns("nl_vars_grp"), d),
      textInput(ns("nl_name"), t_("Nombre de la categoría"), value = t_("NS/NC"), width = "260px"),
      uiOutput(ns("nl_preview")),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("nl_ok"), t_("Convertir los perdidos en categoría"), class = "btn-primary"))))
  })
  observeEvent(input$nl_all, updateSelectizeInput(session, "nl_vars", selected = nl_con_perdidos(data())))
  # Casos perdidos de cada variable elegida (las que no tienen ninguno no cambian)
  nl_counts <- reactive({
    d <- data(); vs <- intersect(input$nl_vars, names(d))
    vapply(stats::setNames(vs, vs), function(v) if (is.factor(d[[v]])) sum(is.na(d[[v]])) else 0L, integer(1))
  })
  output$nl_preview <- renderUI({
    n <- nl_counts(); d <- data()
    req(length(n))
    if (!any(n > 0)) return(div(class = "c-msg-warn", t_("Las variables elegidas no tienen casos perdidos.")))
    sin <- names(n)[n == 0]
    ord <- names(n)[n > 0 & vapply(names(n), function(v) is.ordered(d[[v]]), logical(1))]
    tagList(
      div(class = "c-stats", paste0(fmt_int(sum(n)), t_(" casos perdidos pasarán a la categoría en "), sum(n > 0), t_(" de "), length(n),
                                    if (length(n) == 1) t_(" variable.") else t_(" variables."),
                                    if (length(sin)) paste0(t_(" Sin cambios en: "), paste(utils::head(sin, 6), collapse = ", "),
                                                            if (length(sin) > 6) ", …", "."))),
      if (length(ord)) div(class = "c-msg-warn mt-2", paste0(t_("Dejarán de ser ordinales (la categoría no tiene lugar en la escala): "),
                                                              paste(utils::head(ord, 6), collapse = ", "), if (length(ord) > 6) ", …", ".")))
  })
  observeEvent(input$nl_ok, {
    vs <- input$nl_vars
    if (!length(vs)) return(showNotification(t_("Elige al menos una variable."), type = "error"))
    nombre <- trimws(input$nl_name %||% "")
    if (!nzchar(nombre)) return(showNotification(t_("Escribe el nombre de la categoría."), type = "error"))
    n <- nl_counts()
    if (!any(n > 0)) return(showNotification(t_("Las variables elegidas no tienen casos perdidos: no hay nada que cambiar."),
                                             type = "error", duration = 8))
    if (ctx$add_step(list(op = "na_label_many", vars = vs, label = nombre))) {
      removeModal()
      showNotification(paste0(fmt_int(sum(n)), t_(" casos perdidos pasan a «"), nombre, t_("» en "), sum(n > 0),
                              if (sum(n > 0) == 1) t_(" variable.") else t_(" variables.")), type = "message", duration = 8)
    }
  })

  # Invertir escalas ---------------------------------------------------------------------------
  observeEvent(input$t_reverse, {
    if (!ctx$can_edit()) return(ro_msg())
    showModal(modalDialog(title = t_("Invertir escalas"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Da la vuelta a una escala: en una de 1 a 5, el 1 pasa a ser 5 y el 5 pasa a ser 1. "),
        t_("Sirve para que todos los ítems de un índice vayan en el mismo sentido.")),
      selector_vars("rev_vars", t_("Variables (numéricas u ordinales)"), "scale"),
      group_adder_ui(ns("rev_vars_grp"), data()),
      uiOutput(ns("rev_body")),
      checkboxInput(ns("rev_replace"), t_("Sustituir las variables originales (si no, se crean nuevas terminadas en _inv)"), FALSE),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("rev_ok"), t_("Invertir"), class = "btn-primary"))))
  })
  # Una fila por variable. Las numéricas llevan su propia escala teórica (mínimo y máximo), propuesta a partir de los
  # valores observados y de las etiquetas, sin los códigos de no respuesta.
  rev_num <- function(d, vs) vs[vapply(vs, function(v) is.numeric(d[[v]]), logical(1))]
  output$rev_body <- renderUI({
    d <- data(); vs <- intersect(input$rev_vars, names(d))
    req(length(vs))
    num <- rev_num(d, vs)
    filas <- lapply(vs, function(v) {
      x <- d[[v]]
      if (is.factor(x)) {
        nr <- no_respuesta(levels(x)); lv <- levels(x)[!nr]
        return(tags$tr(tags$td(var_label(d, v)), tags$td(colspan = 3,
          paste(lv[1], "…", utils::tail(lv, 1), "→", utils::tail(lv, 1), "…", lv[1]),
          if (any(nr)) span(class = "c-hint", paste0(" · ", t_("%s queda al final", paste(levels(x)[nr], collapse = ", ")))))))
      }
      k <- match(v, num); r <- rango_escala(x)
      tags$tr(tags$td(var_label(d, v)),
        tags$td(class = "text-end", t_("de %s a %s", fmt_num(min(x, na.rm = TRUE), 0), fmt_num(max(x, na.rm = TRUE), 0))),
        tags$td(numericInput(ns(paste0("rev_min_", k)), NULL, value = isolate(input[[paste0("rev_min_", k)]]) %||% r[1], width = "90px")),
        tags$td(numericInput(ns(paste0("rev_max_", k)), NULL, value = isolate(input[[paste0("rev_max_", k)]]) %||% r[2], width = "90px")))
    })
    tagList(
      tags$table(class = "table table-sm align-middle mb-1",
        tags$thead(tags$tr(tags$th(t_("Variable")), tags$th(class = "text-end", if (length(num)) t_("Observado")),
                           tags$th(if (length(num)) t_("Mínimo")), tags$th(if (length(num)) t_("Máximo")))),
        tags$tbody(filas)),
      if (length(num)) p(class = "c-hint", t_("En las numéricas, el mínimo y el máximo son los de la escala (por ejemplo, de 1 a 10 aunque nadie haya contestado 1). Los valores que quedan fuera, como 98 o 99, se dejan como están.")),
      uiOutput(ns("rev_fuera")))
  })
  rev_limites <- reactive({
    d <- data(); num <- rev_num(d, intersect(input$rev_vars, names(d)))
    lim <- lapply(seq_along(num), function(k) {
      r <- rango_escala(d[[num[k]]])
      mn <- input[[paste0("rev_min_", k)]]; mx <- input[[paste0("rev_max_", k)]]
      list(min = if (is.null(mn) || is.na(mn)) r[1] else mn, max = if (is.null(mx) || is.na(mx)) r[2] else mx)
    })
    stats::setNames(lim, num)
  })
  output$rev_fuera <- renderUI({
    d <- data(); lim <- rev_limites(); req(length(lim))
    avisos <- unlist(lapply(names(lim), function(v) {
      x <- d[[v]]; l <- lim[[v]]
      if (anyNA(c(l$min, l$max))) return(NULL)
      f <- sort(unique(x[!is.na(x) & (x < l$min | x > l$max)]))
      if (length(f)) t_(if (length(f) == 1) "%s: el valor %s queda fuera de la escala (%s casos) y no se invierte."
                        else "%s: los valores %s quedan fuera de la escala (%s casos) y no se invierten.", v,
                        paste(utils::head(f, 5), collapse = ", "), fmt_int(sum(x %in% f)))
    }))
    mal <- names(lim)[vapply(lim, function(l) anyNA(c(l$min, l$max)) || l$min >= l$max, logical(1))]
    tagList(
      if (length(mal)) div(class = "c-msg-error mb-2", t_("Revisa el mínimo y el máximo de: %s.", paste(mal, collapse = ", "))),
      if (length(avisos)) div(class = "c-msg-warn mb-2", lapply(avisos, div)))
  })
  observeEvent(input$rev_ok, {
    d <- data(); vs <- intersect(input$rev_vars, names(d))
    if (!length(vs)) return(showNotification(t_("Elige al menos una variable."), type = "error"))
    lim <- rev_limites()
    mal <- names(lim)[vapply(lim, function(l) anyNA(c(l$min, l$max)) || l$min >= l$max, logical(1))]
    if (length(mal)) return(showNotification(t_("Revisa el mínimo y el máximo de: %s.", paste(mal, collapse = ", ")), type = "error"))
    if (ctx$add_step(list(op = "reverse", vars = vs, replace = isTRUE(input$rev_replace), suffix = "_inv", limits = lim))) removeModal()
  })

  # Índices (escalas) ----------------------------------------------------------------------------
  # Una ventana con tres pestañas: los ítems (sentido, escala y categorías que quedan fuera), el diagnóstico
  # (alfa, omega, alfa ordinal y dimensiones) y el cálculo, con una vista previa del resultado.
  ix_propuesta <- proponer_al_elegir(input, session, "ix_vars", "ix_name", "ix_label",
                                     function(vs) propuesta_nombre_etiqueta(data(), vs))
  observeEvent(input$t_index, abrir_indice())
  abrir_indice <- function(pre = marcadas()) {
    if (!ctx$can_edit()) return(ro_msg())
    d <- data(); pre <- intersect(names(d), pre); p0 <- ix_propuesta(intersect(pre, vars_of(d, "scale", pre)))
    showModal(modalDialog(title = t_("Crear un índice (escala)"), size = "xl", easyClose = TRUE,
      p(class = "c-hint", t_("Resume varias preguntas sobre lo mismo en una sola puntuación. Elige los ítems, revisa si miden de forma coherente lo mismo y decide cómo se calcula.")),
      tabsetPanel(id = ns("ix_tab"), type = "pills",
        tabPanel(t_("1 · Ítems"), value = "items", div(class = "pt-3",
          selector_vars("ix_vars", t_("Ítems del índice"), "scale", t_("Elige dos o más variables"), pre = pre),
          group_adder_ui(ns("ix_vars_grp"), data()),
          uiOutput(ns("ix_items")))),
        tabPanel(t_("2 · Diagnóstico"), value = "diag", div(class = "pt-3",
          div(class = "d-flex flex-wrap column-gap-4",
            checkboxInput(ns("ix_omega"), t_("Omega de McDonald"), TRUE),
            checkboxInput(ns("ix_dims"), t_("Comprobar si miden una sola cosa (análisis paralelo)"), TRUE),
            checkboxInput(ns("ix_ordinal"), t_("Alfa ordinal (ítems tipo Likert, correlaciones policóricas)"), FALSE)),
          uiOutput(ns("ix_diag")))),
        tabPanel(t_("3 · Cálculo y resultado"), value = "calc", div(class = "pt-3",
          div(class = "row g-2",
            div(class = "col-md-4", textInput(ns("ix_name"), t_("Nombre"), value = p0$name, placeholder = "indice_confianza")),
            div(class = "col-md-8", textInput(ns("ix_label"), t_("Etiqueta (opcional)"), value = p0$label, placeholder = t_("Índice de confianza institucional")))),
          radioButtons(ns("ix_method"), t_("Cálculo"), inline = TRUE, t_n(c(
            "Media de los ítems" = "mean", "Suma de los ítems" = "sum", "Contar una respuesta (cuántos «Sí»…)" = "count",
            "De 0 a 100" = "pomp", "Tipificado (media 0, desviación 1)" = "z"))),
          conditionalPanel("input.ix_method == 'count'", ns = ns,
            selectizeInput(ns("ix_count"), t_("Respuesta que se cuenta"), choices = NULL, multiple = TRUE, width = "100%",
                           options = list(placeholder = t_("Elige una o más respuestas")))),
          uiOutput(ns("ix_method_hint")),
          div(class = "row g-2",
            div(class = "col-md-6", conditionalPanel("input.ix_method != 'count'", ns = ns,
              checkboxInput(ns("ix_rescale"), t_("Igualar las escalas de los ítems (cada uno de 0 a 1 antes de combinarlos)"), FALSE))),
            div(class = "col-md-6", numericInput(ns("ix_min"), t_("Ítems respondidos como mínimo"), value = NA, min = 1))),
          uiOutput(ns("ix_preview")),
          plotOutput(ns("ix_hist"), height = "170px")))),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("ix_ok"), t_("Crear índice"), class = "btn-primary"))))
  }
  ix_vs <- reactive(intersect(input$ix_vars, names(data())))
  ix_info <- reactive({                       # escala de cada ítem y categorías que no cuentan
    d <- data()
    lapply(stats::setNames(ix_vs(), ix_vs()), function(v) {
      x <- d[[v]]; it <- puntuar_item(x)
      list(rango = it$rango, fuera = if (is.factor(x)) levels(x)[no_respuesta(levels(x))] else character(),
           n_fuera = if (is.factor(x)) sum(no_respuesta(as.character(x)), na.rm = TRUE) else 0L)
    })
  })
  ix_distintas <- reactive({
    r <- lapply(ix_info(), `[[`, "rango")
    length(r) >= 2 && length(unique(lapply(r, function(x) round(x, 6)))) > 1
  })
  observeEvent(ix_vs(), {
    updateCheckboxInput(session, "ix_rescale", value = ix_distintas())
    updateCheckboxGroupInput(session, "ix_rev", selected = intersect(isolate(input$ix_rev), ix_vs()))
  }, ignoreInit = TRUE)
  ix_rev <- reactive(intersect(input$ix_rev %||% character(), ix_vs()))
  ix_rescale <- reactive(isTRUE(input$ix_rescale) || identical(input$ix_method, "pomp"))
  # Respuestas que se pueden contar: las categorías de respuesta (sin NS/NC) y, en las numéricas con pocos
  # valores, esos valores. Si todos los ítems tienen solo dos respuestas (Sí/No), se propone contar la primera.
  ix_respuestas <- reactive({
    d <- data()
    lapply(stats::setNames(ix_vs(), ix_vs()), function(v) {
      x <- d[[v]]
      if (is.factor(x)) levels(x)[!no_respuesta(levels(x))]
      else { u <- sort(unique(stats::na.omit(as.numeric(x)))); if (length(u) <= 10) as.character(u) else character() }
    })
  })
  ix_count <- reactive(if (identical(input$ix_method, "count")) as.character(input$ix_count))
  observeEvent(ix_vs(), {
    r <- ix_respuestas(); req(length(r) >= 2)
    op <- unique(unlist(r))
    comunes <- Reduce(intersect, r)
    sel <- intersect(isolate(input$ix_count), op)
    if (!length(sel) && length(comunes)) sel <- comunes[1]
    updateSelectizeInput(session, "ix_count", choices = op, selected = sel)
    binarios <- all(lengths(r) == 2)
    if (binarios && (isolate(input$ix_method) %||% "mean") == "mean") updateRadioButtons(session, "ix_method", selected = "count")
  }, ignoreInit = TRUE)
  output$ix_items <- renderUI({
    d <- data(); vs <- ix_vs()
    if (length(vs) < 2) return(p(class = "c-hint", t_("Elige al menos dos ítems.")))
    inf <- ix_info()
    escala <- function(v) {
      r <- inf[[v]]$rango
      if (is.factor(d[[v]])) t_("%s categorías (%s … %s)", r[2], levels(d[[v]])[!no_respuesta(levels(d[[v]]))][1],
                                utils::tail(levels(d[[v]])[!no_respuesta(levels(d[[v]]))], 1))
      else t_("de %s a %s", fmt_num(r[1], if (all(r == round(r))) 0 else 2), fmt_num(r[2], if (all(r == round(r))) 0 else 2))
    }
    tab <- data.frame(check.names = FALSE,
      `Ítem` = vapply(vs, function(v) var_label(d, v), ""),
      Escala = vapply(vs, escala, ""),
      `No cuentan (perdidos)` = vapply(vs, function(v) if (length(inf[[v]]$fuera))
        paste0(paste(inf[[v]]$fuera, collapse = ", "), " (", fmt_int(inf[[v]]$n_fuera), ")") else "—", ""))
    names(tab) <- t_(names(tab))
    tagList(
      div(style = "overflow-x:auto", html_table(tab)),
      if (any(lengths(lapply(inf, `[[`, "fuera")))) p(class = "c-hint", t_("Las categorías de no respuesta (NS/NC, No sabe, No procede…) no forman parte de la escala: cuentan como perdidos.")),
      {
        sosp <- Filter(length, lapply(stats::setNames(vs, vs), function(v) suspicious_codes(d[[v]])))
        if (length(sosp)) div(class = "c-msg-warn mb-2", t_("Valores que parecen códigos de no respuesta y contarían como puntuaciones: %s. Márcalos antes como perdidos con «Convertir valores en perdidos».",
          paste(vapply(names(sosp), function(v) paste0(v, " (", paste(sosp[[v]], collapse = ", "), ")"), ""), collapse = "; ")))
      },
      if (ix_distintas()) div(class = "c-msg-warn mb-2", t_("Los ítems no tienen la misma escala: se igualan (cada uno de 0 a 1) para que todos pesen lo mismo. Puedes cambiarlo en «3 · Cálculo y resultado».")),
      checkboxGroupInput(ns("ix_rev"), t_("Ítems que van en sentido contrario (se invierten dentro del índice)"), inline = TRUE,
        choiceNames = unname(vapply(vs, function(v) var_label(d, v), "")), choiceValues = vs,
        selected = intersect(isolate(input$ix_rev), vs)))
  })
  ix_m <- reactive({ vs <- ix_vs(); req(length(vs) >= 2); items_matrix(data(), vs, ix_rev(), ix_rescale(), ix_count()) })
  ix_dg <- reactive(escala_diagnostico(ix_m(), omega = isTRUE(input$ix_omega), ordinal = isTRUE(input$ix_ordinal),
                                       dims = isTRUE(input$ix_dims)))
  output$ix_diag <- renderUI({
    d <- data(); vs <- ix_vs()
    if (length(vs) < 2) return(p(class = "c-hint", t_("Elige al menos dos ítems en «1 · Ítems».")))
    dg <- tryCatch(ix_dg(), error = function(e) e)
    if (inherits(dg, "error")) return(div(class = "c-msg-error", error_es(dg)))
    if (is.null(dg$items)) return(p(class = "c-hint", t_("No hay casos suficientes con todos los ítems para el diagnóstico.")))
    neg <- dg$items$item[!is.na(dg$items$r_item_total) & dg$items$r_item_total < 0]
    cifras <- c(t_("Alfa de Cronbach: %s", alpha_text(dg$alpha)),
                if (!is.null(dg$omega)) t_("Omega de McDonald: %s", alpha_text(dg$omega)),
                if (!is.null(dg$alpha_ord)) t_("Alfa ordinal: %s", alpha_text(dg$alpha_ord)),
                t_("%s casos con todos los ítems", fmt_int(dg$n)))
    tab <- data.frame(check.names = FALSE,
      `Ítem` = vapply(dg$items$item, function(v) var_label(d, v), ""),
      `Correlación con el resto` = fmt_num(dg$items$r_item_total, 2),
      `Alfa si se quita` = fmt_num(dg$items$alpha_sin, 2))
    if (!is.null(dg$cargas)) tab[[t_("Carga en el factor")]] <- fmt_num(unname(dg$cargas[dg$items$item]), 2)
    names(tab)[1:3] <- t_(names(tab)[1:3])
    tagList(
      div(class = "c-stats mb-2", tags$strong(paste(cifras, collapse = " · "))),
      if (isTRUE(input$ix_ordinal) && !isTRUE(dg$ordinal_posible))
        p(class = "c-hint", t_("El alfa ordinal solo se calcula si todos los ítems tienen 10 valores distintos o menos.")),
      if (length(neg)) div(class = "c-msg-warn mb-2",
        t_("Estos ítems van en sentido contrario al resto: %s.", paste(vapply(neg, function(v) var_label(d, v), ""), collapse = ", ")), " ",
        actionLink(ns("ix_auto_rev"), t_("Invertirlos dentro del índice"))),
      if (length(dg$grupos)) div(class = "c-msg-warn mb-2", t_("Grupos de ítems que van juntos:"),
        tags$ul(class = "mb-0", lapply(dg$grupos, function(g) tags$li(paste(vapply(g, function(v) var_label(d, v), ""), collapse = ", "))))),
      tags$ul(class = "small-2", lapply(escala_lectura(dg), tags$li)),
      div(style = "overflow-x:auto", html_table(tab)),
      p(class = "c-hint", t_("Fiabilidad: a partir de 0,70 se considera aceptable; 0,80, buena, y 0,90, excelente.")))
  })
  observeEvent(input$ix_auto_rev, {
    dg <- tryCatch(ix_dg(), error = function(e) NULL); req(dg$items)
    neg <- dg$items$item[!is.na(dg$items$r_item_total) & dg$items$r_item_total < 0]
    # los que ya estaban invertidos y salen al revés vuelven a su sentido
    nuevo <- union(setdiff(ix_rev(), neg), setdiff(neg, ix_rev()))
    updateCheckboxGroupInput(session, "ix_rev", selected = nuevo)
  })
  output$ix_method_hint <- renderUI(p(class = "c-hint", t_(switch(input$ix_method %||% "mean",
    sum = "La suma se prorratea si a un caso le falta algún ítem (media × número de ítems).",
    count = "En cuántos ítems se dio esa respuesta: de 0 al número de ítems. Un ítem invertido cuenta cuando NO se dio. Los que no contestaron un ítem no suman en él.",
    pomp = "0 es la puntuación más baja posible y 100 la más alta: cómodo para comparar índices de escalas distintas.",
    z = "Cada caso, en desviaciones respecto a la media de la muestra (sin ponderar): por encima o por debajo de la media.",
    "La media conserva la escala de los ítems (por ejemplo, de 1 a 5)."))))
  ix_valor <- reactive({
    vs <- ix_vs(); req(length(vs) >= 2)
    mv <- input$ix_min
    if (identical(input$ix_method, "count")) req(length(ix_count()))
    build_index(data(), vs, input$ix_method %||% "mean", if (!is.null(mv) && !is.na(mv)) as.integer(mv), ix_rev(), ix_rescale(), ix_count())
  })
  output$ix_preview <- renderUI({
    if (length(ix_vs()) < 2) return(p(class = "c-hint", t_("Elige al menos dos ítems en «1 · Ítems».")))
    x <- tryCatch(ix_valor(), error = function(e) e)
    if (inherits(x, "error")) return(div(class = "c-msg-error", error_es(x)))
    ok <- !is.na(x)
    if (!any(ok)) return(div(class = "c-msg-warn", t_("Ningún caso tiene respondidos suficientes ítems.")))
    div(class = "c-stats", t_("Tendrán índice %s de %s casos (%s). Media %s · desviación %s · de %s a %s.",
      fmt_int(sum(ok)), fmt_int(length(x)), fmt_pct(mean(ok)), fmt_num(mean(x[ok]), 2), fmt_num(stats::sd(x[ok]), 2),
      fmt_num(min(x[ok]), if (all(x[ok] == round(x[ok]))) 0 else 2), fmt_num(max(x[ok]), if (all(x[ok] == round(x[ok]))) 0 else 2)))
  })
  output$ix_hist <- renderPlot({
    x <- tryCatch(ix_valor(), error = function(e) NULL); req(x, any(!is.na(x)))
    op <- graphics::par(mar = c(3, 3, 0.5, 0.5), mgp = c(1.8, 0.6, 0), cex = 0.85); on.exit(graphics::par(op))
    u <- stats::na.omit(x)
    cortes <- if (all(u == round(u)) && diff(range(u)) <= 30) seq(min(u) - 0.5, max(u) + 0.5, 1)   # una barra por valor
              else min(30, max(5, length(unique(u))))
    graphics::hist(x, breaks = cortes, main = NULL, col = "#236CDB",
                   border = "white", xlab = t_("Índice"), ylab = t_("Casos"))
  })
  observeEvent(input$ix_ok, {
    vs <- input$ix_vars
    if (length(vs) < 2) return(showNotification(t_("Un índice necesita al menos dos variables."), type = "error"))
    nm <- trimws(input$ix_name %||% "")
    if (!nzchar(nm)) {
      updateTabsetPanel(session, "ix_tab", selected = "calc")
      return(showNotification(t_("Escribe el nombre del índice."), type = "error"))
    }
    mv <- input$ix_min
    if (identical(input$ix_method, "count") && !length(ix_count())) {
      updateTabsetPanel(session, "ix_tab", selected = "calc")
      return(showNotification(t_("Elige qué respuesta se cuenta."), type = "error"))
    }
    step <- compact(list(op = "index", to = nm, vars = vs, method = input$ix_method %||% "mean", count = ix_count(),
                 min_valid = if (!is.null(mv) && !is.na(mv)) as.integer(mv), label = trimws(input$ix_label %||% ""),
                 reversed = if (length(ix_rev())) ix_rev(), rescale = if (ix_rescale() && !input$ix_method %in% c("pomp", "count")) TRUE))
    if (ctx$add_step(step)) { removeModal(); sel(nm) }
  })

  # Unir otro archivo --------------------------------------------------------------------------
  merge_state <- reactiveValues(file = NULL, data = NULL, source = NULL)
  drop_pending <- function() {
    if (!is.null(merge_state$file)) {
      usado <- any(vapply(proj$recipe, function(s) identical(s$file, merge_state$file), logical(1)))
      if (!usado) unlink(file.path(annex_dir(proj$dir), merge_state$file))
    }
    merge_state$file <- NULL; merge_state$data <- NULL; merge_state$source <- NULL
  }
  observeEvent(input$t_merge, {
    if (!ctx$can_edit()) return(ro_msg())
    drop_pending()
    max_mb <- as.numeric(get_setting(ctx$con, "max_mb"))
    showModal(modalDialog(title = t_("Unir otro archivo"), size = "l", easyClose = FALSE,
      p(class = "c-hint", t_("Añade a este proyecto los "), tags$strong(t_("casos")), t_(" de otro archivo con las mismas preguntas (por ejemplo, otra oleada), "),
        t_("o nuevas "), tags$strong(t_("variables")), t_(" de los mismos casos emparejándolos por un identificador.")),
      div(`data-max-mb` = max_mb,
        fileInput(ns("mg_file"), t_("Archivo"), accept = paste0(".", names(formatos_app())), width = "100%",
                  buttonLabel = t_("Elegir…"), placeholder = if (formatos_r_permitidos()) "SPSS, Stata, R, CSV, Excel…" else "SPSS, Stata, CSV, Excel…")),
      uiOutput(ns("mg_body")),
      footer = tagList(actionButton(ns("mg_cancel"), t_("Cancelar"), class = "btn-light-c"),
                       actionButton(ns("mg_ok"), t_("Unir"), class = "btn-primary"))))
  })
  observeEvent(input$mg_cancel, { drop_pending(); removeModal() })
  observeEvent(input$mg_file, {
    f <- input$mg_file
    req(f)
    drop_pending()
    r <- save_annex(ctx$con, ctx$state$user, proj$dir, f$datapath, f$name)
    if (!isTRUE(r$ok)) return(showNotification(r$error, type = "error", duration = 8))
    merge_state$file <- r$file; merge_state$data <- r$data; merge_state$source <- f$name
  })
  output$mg_body <- renderUI({
    b <- merge_state$data
    req(b)
    d <- data()
    comunes <- intersect(names(d), names(b))
    claves <- comunes[vapply(comunes, function(v) !anyDuplicated(stats::na.omit(clave_union(b[[v]]))), logical(1))]
    tagList(
      div(class = "c-stats mb-2", tags$strong(merge_state$source), ": ", fmt_int(nrow(b)), t_(" casos · "), ncol(b), t_(" variables · "),
          length(comunes), t_(" con el mismo nombre que en este proyecto.")),
      radioButtons(ns("mg_mode"), t_("¿Qué quieres añadir?"),
        t_n(c("Casos: el otro archivo tiene las mismas preguntas y otros casos" = "append",
          "Variables: el otro archivo tiene los mismos casos y otras preguntas" = "join")),
        selected = isolate(input$mg_mode) %||% (if (length(comunes) >= 0.7 * ncol(b)) "append" else "join")),
      conditionalPanel("input.mg_mode == 'append'", ns = ns,
        div(class = "c-hint mb-2",
          if (length(setdiff(names(b), names(d)))) paste0(t_("Variables solo en el archivo nuevo (quedarán vacías en los casos actuales): "),
                                                         paste(utils::head(setdiff(names(b), names(d)), 8), collapse = ", "),
                                                         if (length(setdiff(names(b), names(d))) > 8) ", … " else ". "),
          if (length(setdiff(names(d), names(b)))) paste0(t_("Variables que faltan en el archivo nuevo (quedarán vacías en los casos añadidos): "),
                                                         paste(utils::head(setdiff(names(d), names(b)), 8), collapse = ", "),
                                                         if (length(setdiff(names(d), names(b))) > 8) ", …" else ".")),
        textInput(ns("mg_origin"), t_("Variable que indica el archivo de origen (opcional)"), value = "origen")),
      conditionalPanel("input.mg_mode == 'join'", ns = ns,
        div(class = "row g-2",
          div(class = "col-md-6", selectInput(ns("mg_by"), t_("Identificador en este proyecto"), names(d),
                                              selected = intersect(c(claves, id_like_vars(d)), names(d))[1])),
          div(class = "col-md-6", selectInput(ns("mg_by_other"), t_("Identificador en el otro archivo"), names(b),
                                              selected = intersect(c(claves, id_like_vars(b)), names(b))[1]))),
        selectizeInput(ns("mg_vars"), t_("Variables que se añaden"), names(b), selected = setdiff(names(b), comunes),
                       multiple = TRUE, width = "100%", options = opciones_ordenadas()),
        uiOutput(ns("mg_match"))))
  })
  output$mg_match <- renderUI({
    b <- merge_state$data; d <- data()
    req(b, input$mg_by %in% names(d), input$mg_by_other %in% names(b))
    kb <- clave_union(b[[input$mg_by_other]])
    rep_b <- unique(kb[!is.na(kb) & duplicated(kb)])
    if (length(rep_b)) return(div(class = "c-msg-error", t_("«%s» se repite en el otro archivo (%s…): así no se sabe con qué caso emparejar. Elige otro identificador.",
                                                             input$mg_by_other, paste(utils::head(rep_b, 3), collapse = ", "))))
    hit <- sum(clave_union(d[[input$mg_by]]) %in% kb[!is.na(kb)])
    cls <- if (hit == 0) "c-msg-error" else if (hit < nrow(d)) "c-msg-warn" else "c-stats"
    div(class = cls, paste0(fmt_int(hit), t_(" de "), fmt_int(nrow(d)), t_(" casos encuentran pareja en el otro archivo"),
        if (hit < nrow(d) && hit > 0) t_(" (los demás quedarán vacíos en las variables nuevas)"), "."))
  })
  observeEvent(input$mg_ok, {
    if (is.null(merge_state$file)) return(showNotification(t_("Elige primero el archivo."), type = "error"))
    step <- if (identical(input$mg_mode, "join")) {
      list(op = "join", file = merge_state$file, source = merge_state$source, by = input$mg_by,
           by_other = input$mg_by_other, vars = input$mg_vars)
    } else {
      o <- trimws(input$mg_origin %||% "")
      list(op = "append", file = merge_state$file, source = merge_state$source,
           origin = if (nzchar(o)) o, labels = c(proj$info$archivo %||% "Original", merge_state$source))
    }
    if (!is.null(step$origin)) {
      ok <- tryCatch({ valid_new_name(data(), step$origin); TRUE }, error = function(e) { notify_error(e); FALSE })
      if (!ok) return()
    }
    if (ctx$add_step(step)) {
      merge_state$file <- NULL; merge_state$data <- NULL
      removeModal()
      showNotification(t_("Archivo unido. El cambio aparece en el historial y se puede quitar."), type = "message")
    }
  })

  datos_tools2_server(input, output, session, ctx, sel, selector_vars, vars_of, ro_msg,
                      abrir = list(indice = abrir_indice, recode_many = abrir_recode_many))

  # Libro de códigos ---------------------------------------------------------------------------
  for (fmt in c("docx", "xlsx")) local({
    f <- fmt
    output[[paste0("dl_codebook_", f)]] <- downloadHandler(
      filename = function() paste0(safe_filename(proj$info$nombre), "_libro_de_codigos.", f),
      content = function(file) write_codebook(data(), file, f, title = paste(t_("Libro de códigos ·"), proj$info$nombre),
                                              recipe = proj$recipe))
    outputOptions(output, paste0("dl_codebook_", f), suspendWhenHidden = FALSE)
  })
}
