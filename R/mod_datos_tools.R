# Paso 1 · Datos: herramientas (fase 2) ---------------------------------------------------------
# Revisar problemas, recodificar varias variables, marcar perdidos en varias, invertir
# escalas, crear índices, unir otro archivo y libro de códigos. Se llama desde mod_datos_server().

datos_tools_menu <- function(ns) {
  div(class = "dropdown", id = ns("tools"),
    tags$button(class = "btn btn-outline-primary dropdown-toggle", type = "button", `data-bs-toggle` = "dropdown",
                t_("Herramientas")),
    tags$ul(class = "dropdown-menu dropdown-menu-end",
      tags$li(tags$h6(class = "dropdown-header", t_("Organizar"))),
      tags$li(actionLink(ns("t_regex"), t_("Renombrar con una expresión regular"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_order"), t_("Ordenar las variables"), class = "dropdown-item")),
      tags$li(tags$hr(class = "dropdown-divider")),
      tags$li(tags$h6(class = "dropdown-header", t_("Transformar"))),
      tags$li(actionLink(ns("t_type_many"), t_("Cambiar el tipo de variables"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_recode_many"), t_("Recodificar varias variables"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_missing_many"), t_("Asignar perdidos en variables"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_nalabel_many"), t_("Dar nombre a los perdidos (NS/NC)"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_reverse"), t_("Invertir escalas"), class = "dropdown-item")),
      tags$li(actionLink(ns("t_index"), t_("Crear un índice (alfa de Cronbach)"), class = "dropdown-item")),
      tags$li(tags$hr(class = "dropdown-divider")),
      tags$li(tags$h6(class = "dropdown-header", t_("Fusionar"))),
      tags$li(actionLink(ns("t_merge"), t_("Unir otro archivo (casos o variables)"), class = "dropdown-item")),
      tags$li(tags$hr(class = "dropdown-divider")),
      tags$li(tags$h6(class = "dropdown-header", t_("Libro de códigos"))),
      tags$li(downloadLink(ns("dl_codebook_docx"), "Word (.docx)", class = "dropdown-item")),
      tags$li(downloadLink(ns("dl_codebook_xlsx"), "Excel (.xlsx)", class = "dropdown-item"))))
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
  selector_vars <- function(id, etiqueta, kind, placeholder = NULL, d = data()) {
    s <- intersect(names(d), marcadas())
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
  observeEvent(input$t_recode_many, {
    if (!ctx$can_edit()) return(ro_msg())
    showModal(modalDialog(title = t_("Recodificar varias variables a la vez"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Aplica la misma agrupación de categorías a varias variables (por ejemplo, una batería de preguntas "),
        t_("con las mismas respuestas). Se crea una variable nueva por cada una; las originales no se tocan.")),
      selector_vars("rm_vars", t_("Variables categóricas"), "factor", t_("Elige dos o más variables")),
      group_adder_ui(ns("rm_vars_grp"), data()),
      uiOutput(ns("rm_body")),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("rm_ok"), t_("Crear variables"), class = "btn-primary"))))
  })
  output$rm_body <- renderUI({
    d <- data(); vs <- intersect(input$rm_vars, names(d))
    req(length(vs))
    lv <- unique(unlist(lapply(vs, function(v) levels(d[[v]]))))
    iguales <- all(vapply(vs, function(v) identical(levels(d[[v]]), levels(d[[vs[1]]])), logical(1)))
    n <- input$rm_ngroups %||% 2
    req(!is.na(n), cancelOutput = TRUE)       # casilla vacía (se está escribiendo otro número): se deja lo que había
    k <- max(2, min(10, n))
    session$userData$n_grupos_rm <- k
    tagList(
      if (!iguales) div(class = "c-msg-warn mb-2", t_("Las variables no tienen exactamente las mismas categorías: se muestran todas juntas.")),
      numericInput(ns("rm_ngroups"), t_("Número de grupos"), value = k, min = 2, max = 10, width = "160px"),
      div(class = "c-bucket",
        do.call(sortable::bucket_list, c(
          list(header = NULL, group_name = ns("rm_bucket"), orientation = "vertical",
               sortable::add_rank_list(t_("Sin agrupar"), labels = lv, input_id = ns("rm_grp_0"))),
          lapply(seq_len(k), function(i) sortable::add_rank_list(paste(t_("Grupo"), i), labels = NULL, input_id = ns(paste0("rm_grp_", i))))))),
      div(class = "row g-2",
        lapply(seq_len(k), function(i) div(class = "col-6 col-md-4",
          textInput(ns(paste0("rm_gname_", i)), paste(t_("Nombre del grupo"), i), value = isolate(input[[paste0("rm_gname_", i)]]) %||% paste(t_("Grupo"), i))))),
      div(class = "row g-2",
        div(class = "col-md-7", radioButtons(ns("rm_others"), t_("Las categorías sin agrupar…"),
                                             t_n(c("pasan a ser perdidos" = "na", "se mantienen como están" = "keep")), inline = TRUE)),
        div(class = "col-md-5", textInput(ns("rm_suffix"), t_("Terminación del nombre nuevo"), value = "_r"))))
  })
  observeEvent(input$rm_ok, {
    vs <- input$rm_vars
    if (length(vs) < 1) return(showNotification(t_("Elige al menos una variable."), type = "error"))
    n <- input$rm_ngroups %||% 2                   # con la casilla vacía, los grupos que hay en pantalla
    k <- if (is.na(n)) session$userData$n_grupos_rm %||% 2 else max(2, min(10, n))
    groups <- list()
    for (i in seq_len(k)) {
      items <- unlist(input[[paste0("rm_grp_", i)]])
      if (length(items)) groups <- c(groups, list(list(name = trimws(input[[paste0("rm_gname_", i)]] %||% paste(t_("Grupo"), i)), from = items)))
    }
    if (!length(groups)) return(showNotification(t_("Arrastra al menos una categoría a un grupo."), type = "error"))
    if (anyDuplicated(vapply(groups, `[[`, "", "name"))) return(showNotification(t_("Los grupos deben tener nombres distintos."), type = "error"))
    suf <- trimws(input$rm_suffix %||% "_r"); if (!nzchar(suf)) suf <- "_r"
    if (ctx$add_step(list(op = "recode_many", vars = vs, groups = groups, others = input$rm_others %||% "na", suffix = suf))) {
      removeModal()
      showNotification(t_("Creadas %s variables nuevas.", length(vs)), type = "message")
    }
  })

  # Asignar perdidos en variables ------------------------------------------------------------------
  observeEvent(input$t_missing_many, {
    if (!ctx$can_edit()) return(ro_msg())
    showModal(modalDialog(title = t_("Asignar perdidos en variables"), size = "l", easyClose = TRUE,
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
        checkboxGroupInput(ns("pv_levels"), t_("Categorías que son no-respuesta (en las variables categóricas)"),
                           choiceNames = paste0(lv, " (", n, ")"), choiceValues = lv, selected = isolate(input$pv_levels))
      },
      if (length(nu)) {
        sosp <- sort(unique(unlist(lapply(nu, function(v) suspicious_codes(d[[v]])))))
        if (length(sosp)) div(class = "c-stats mb-2", t_("Posibles códigos de no-respuesta en las numéricas: "),
                              tags$strong(paste(sosp, collapse = ", ")), " · ",
                              tags$a(href = "#", onclick = sprintf(
                                "event.preventDefault(); var i=document.getElementById('%s'); i.value='%s'; $(i).trigger('change');",
                                ns("pv_values"), paste(sosp, collapse = ", ")), "usar estos"))
      })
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

  # Dar nombre a los perdidos (NS/NC) en variables ------------------------------------------------
  # Los perdidos de las variables categóricas pasan a ser una categoría más, que sale en las tablas.
  nl_con_perdidos <- function(d) {
    fs <- unname(vars_of(d, "factor"))
    fs[vapply(fs, function(v) anyNA(d[[v]]), logical(1))]
  }
  observeEvent(input$t_nalabel_many, {
    if (!ctx$can_edit()) return(ro_msg())
    d <- data(); con <- nl_con_perdidos(d)
    showModal(modalDialog(title = t_("Dar nombre a los perdidos"), size = "l", easyClose = TRUE,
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
  output$rev_body <- renderUI({
    d <- data(); vs <- intersect(input$rev_vars, names(d))
    req(length(vs))
    num <- vs[vapply(vs, function(v) is.numeric(d[[v]]), logical(1))]
    filas <- lapply(vs, function(v) {
      x <- d[[v]]
      desc <- if (is.factor(x)) paste(levels(x)[1], "…", utils::tail(levels(x), 1), "→", utils::tail(levels(x), 1), "…", levels(x)[1])
              else paste0(t_("valores de "), fmt_num(min(x, na.rm = TRUE), 0), t_(" a "), fmt_num(max(x, na.rm = TRUE), 0))
      tags$li(tags$code(v), " · ", desc)
    })
    tagList(tags$ul(class = "small-2", filas),
      if (length(num)) div(class = "row g-2",
        div(class = "col-12 c-hint", t_("Escala teórica de las numéricas (déjalo vacío para usar el mínimo y el máximo observados de cada una):")),
        div(class = "col-6 col-md-3", numericInput(ns("rev_min"), t_("Mínimo"), value = NA)),
        div(class = "col-6 col-md-3", numericInput(ns("rev_max"), t_("Máximo"), value = NA))))
  })
  observeEvent(input$rev_ok, {
    d <- data(); vs <- intersect(input$rev_vars, names(d))
    if (!length(vs)) return(showNotification(t_("Elige al menos una variable."), type = "error"))
    lim <- list()
    for (v in vs) if (is.numeric(d[[v]])) {
      mn <- if (is.na(input$rev_min %||% NA)) min(d[[v]], na.rm = TRUE) else input$rev_min
      mx <- if (is.na(input$rev_max %||% NA)) max(d[[v]], na.rm = TRUE) else input$rev_max
      lim[[v]] <- list(min = mn, max = mx)
    }
    if (ctx$add_step(list(op = "reverse", vars = vs, replace = isTRUE(input$rev_replace), suffix = "_inv", limits = lim))) removeModal()
  })

  # Índices ------------------------------------------------------------------------------------
  observeEvent(input$t_index, {
    if (!ctx$can_edit()) return(ro_msg())
    showModal(modalDialog(title = t_("Crear un índice"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Resume varias preguntas sobre lo mismo en una sola puntuación (media o suma). "),
        t_("El alfa de Cronbach indica si los ítems miden de forma coherente lo mismo (a partir de 0,70 se considera aceptable).")),
      selector_vars("ix_vars", t_("Ítems del índice"), "scale", t_("Elige dos o más variables")),
      group_adder_ui(ns("ix_vars_grp"), data()),
      uiOutput(ns("ix_alpha")),
      div(class = "row g-2",
        div(class = "col-md-4", textInput(ns("ix_name"), t_("Nombre"), placeholder = "indice_confianza")),
        div(class = "col-md-8", textInput(ns("ix_label"), t_("Etiqueta (opcional)"), placeholder = t_("Índice de confianza institucional")))),
      div(class = "row g-2",
        div(class = "col-md-6", radioButtons(ns("ix_method"), t_("Cálculo"), t_n(c("Media de los ítems" = "mean", "Suma de los ítems" = "sum")), inline = TRUE)),
        div(class = "col-md-6", numericInput(ns("ix_min"), t_("Ítems respondidos como mínimo"), value = NA, min = 1))),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("ix_ok"), t_("Crear índice"), class = "btn-primary"))))
  })
  output$ix_alpha <- renderUI({
    d <- data(); vs <- intersect(input$ix_vars, names(d))
    if (length(vs) < 2) return(p(class = "c-hint", t_("Elige al menos dos ítems para ver el alfa de Cronbach.")))
    a <- tryCatch(cronbach_alpha(items_matrix(d, vs)), error = function(e) e)
    if (inherits(a, "error")) return(div(class = "c-msg-error", error_es(a)))
    neg <- a$items$item[!is.na(a$items$r_item_total) & a$items$r_item_total < 0]
    tab <- data.frame(Ítem = vapply(a$items$item, function(v) var_label(d, v), ""),
                      `Correlación con el resto` = fmt_num(a$items$r_item_total, 2),
                      `Alfa si se quita` = fmt_num(a$items$alpha_sin, 2), check.names = FALSE)
    tagList(
      div(class = "c-stats mb-2", tags$strong(t_("Alfa de Cronbach: "), alpha_text(a$alpha)), " · ", fmt_int(a$n), t_(" casos con todos los ítems.")),
      if (length(neg)) div(class = "c-msg-warn mb-2", paste0(t_("Estos ítems van en sentido contrario al resto: "), paste(neg, collapse = ", "),
                           t_(". Inviértelos antes (Herramientas → Invertir escalas)."))),
      div(style = "overflow-x:auto", html_table(tab)))
  })
  observeEvent(input$ix_ok, {
    vs <- input$ix_vars
    nm <- trimws(input$ix_name %||% "")
    mv <- input$ix_min
    step <- list(op = "index", to = nm, vars = vs, method = input$ix_method %||% "mean",
                 min_valid = if (!is.null(mv) && !is.na(mv)) as.integer(mv), label = trimws(input$ix_label %||% ""))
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
    claves <- comunes[vapply(comunes, function(v) !anyDuplicated(stats::na.omit(as.character(b[[v]]))), logical(1))]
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
    hit <- sum(as.character(d[[input$mg_by]]) %in% as.character(b[[input$mg_by_other]]))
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
