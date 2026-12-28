# Datos · Variables: lista, selección de varias y organización ------------------------------
# Tabla de variables con casillas, filtros por grupo y por visibilidad, barra de acciones
# sobre la selección, tarjeta de grupos, renombrar con expresión regular y ordenar.
# Todo lo que cambia algo es un paso del historial (ver R/vargroups.R).

datos_vars_ui <- function(ns) {
  tagList(
    uiOutput(ns("vfilters")),
    uiOutput(ns("bulk")))
}

# Nombre para mostrar: «Etiqueta (nombre)»
var_display <- function(d, vars) {
  stats::setNames(vars, vapply(vars, function(v) { l <- var_label(d, v); if (identical(l, v)) v else paste0(l, " (", v, ")") }, ""))
}

# Lo que puede ir en un grupo, en el orden de la lista: las variables y los conjuntos de respuesta múltiple («mr:»).
grupo_opciones <- function(d) {
  vars <- var_display(d, names(d))
  sets <- mrsets(d)
  if (!length(sets)) return(vars)
  nombres <- vapply(sets, function(s) {
    n <- paste0("m.", s$name); l <- s$label %||% ""
    if (nzchar(l) && !identical(l, n)) paste0(l, " (", n, ")") else n
  }, "")
  todo <- c(vars, stats::setNames(vg_claves_mr(d), nombres))
  pos <- c(seq_along(vars), vapply(sets, function(s) suppressWarnings(min(match(s$vars, names(d)), na.rm = TRUE)) - 0.5, numeric(1)))
  todo[order(pos)]
}

js_str <- function(x) as.character(jsonlite::toJSON(as.character(x), auto_unbox = TRUE))

# Tipos a los que se puede pasar un grupo de variables (los mismos que en la pestaña Tipo de una variable)
tipos_var <- c("Categórica (sin orden)" = "categórica", "Ordinal (con orden)" = "ordinal",
               "Numérica" = "numérica", "Texto" = "texto")

# Filas de la lista de variables: las variables y, intercalados, los conjuntos de respuesta múltiple
# (con el prefijo «m.» y justo antes de la primera variable que los forma). `clave` identifica la fila (el
# nombre de la variable o «mr:conjunto»); `nombre` es lo que se ve. La casilla marca variables y conjuntos
# (para los grupos y para ocultar); pulsar un conjunto abre su edición.
vars_rows <- function(d) {
  vi <- var_info(d)
  g <- vgroups(d)
  vi$grupos <- vapply(vi$nombre, function(v) paste(names(g)[vapply(g, function(x) v %in% x$vars, logical(1))], collapse = ", "), "")
  vi$oculta <- vi$nombre %in% hidden_vars(d)
  vi$clave <- vi$nombre
  vi$es_mr <- rep(FALSE, nrow(vi))
  vi$orden <- as.numeric(seq_len(nrow(vi)))
  sets <- mrsets(d)
  if (length(sets) && nrow(vi)) {
    filas <- do.call(rbind, lapply(sets, function(s) {
      m <- tryCatch(mr_incidences(d, s), error = function(e) NULL)
      pos <- suppressWarnings(min(match(s$vars, names(d)), na.rm = TRUE))
      data.frame(nombre = paste0("m.", s$name), etiqueta = s$label %||% "", tipo = "múltiple",
                 valores = if (is.null(m)) "—" else paste(ncol(m), if (ncol(m) == 1) t_("opción") else t_("opciones")),
                 # casos que no responden a ninguna opción del conjunto
                 perdidos = if (is.null(m) || !ncol(m) || !nrow(m)) 0 else mean(!mr_validos(m)),
                 # en los grupos, el conjunto está si se metió él o si lo están todas sus variables
                 grupos = paste(names(g)[vapply(g, function(x) vg_tiene_set(x$vars, s), logical(1))], collapse = ", "),
                 oculta = mr_is_hidden(s),                      # marca propia del conjunto, no la de sus variables
                 clave = paste0("mr:", s$name), es_mr = TRUE,
                 orden = if (is.finite(pos)) pos - 0.5 else nrow(vi) + 1, stringsAsFactors = FALSE)
    }))
    vi <- rbind(vi, filas)
    vi <- vi[order(vi$orden), , drop = FALSE]
    rownames(vi) <- NULL
  }
  vi
}

# Unas claves de la lista (las marcadas, las de «Ver solo estas») tras un cambio en los datos, que tenían las claves
# `antes` y ahora `ahora`: las que han cambiado de nombre (mismo puesto, con un nombre que no existía) siguen con
# el nuevo y las que ya no están se van. Con `nuevas`, se añaden las que no existían (una recodificación, un
# conjunto recién creado), para que se vean.
seguir_claves <- function(claves, antes, ahora, nuevas = TRUE) {
  if (length(antes) == length(ahora)) {
    i <- which(antes != ahora & !antes %in% ahora & !ahora %in% antes)
    j <- match(claves, antes[i])
    claves[!is.na(j)] <- ahora[i][j[!is.na(j)]]
    antes[i] <- ahora[i]
  }
  c(intersect(claves, ahora), if (nuevas) setdiff(ahora, antes))
}

datos_vars_server <- function(input, output, session, ctx, sel) {
  ns <- session$ns
  data <- ctx$data
  proj <- ctx$proj
  gfilter <- reactiveVal(character())     # grupos con los que se filtra la lista
  preselect <- reactiveVal(NULL)          # variables que se marcan al volver a dibujar la tabla
  solo <- reactiveVal(NULL)               # «Ver solo estas»: las claves que se muestran; NULL, la lista de siempre
  ro <- function() {
    if (ctx$can_edit()) return(FALSE)
    showNotification(t_("Este proyecto es de solo lectura."), type = "error")
    TRUE
  }
  set_groups <- function(g) ctx$upsert_step(list(op = "vgroups",
    groups = unname(lapply(g, function(x) list(name = x$name, vars = as.character(x$vars))))))
  set_hidden <- function(h) ctx$upsert_step(list(op = "hidden", vars = as.character(intersect(names(data()), h))))
  # los conjuntos se ocultan por sí mismos, uno a uno (paso mrset_hide)
  set_sets_hidden <- function(claves, oculto) {
    for (n in sub("^mr:", "", claves)) {
      set <- mrsets(data())[[n]]
      if (is.null(set) || identical(mr_is_hidden(set), oculto)) next
      ctx$upsert_step(list(op = "mrset_hide", name = n, hidden = oculto),
                      same = function(prev) identical(prev$op, "mrset_hide") && identical(prev$name, n))
    }
  }

  # Lista ----------------------------------------------------------------------------------
  vinfo <- reactive(vars_rows(data()))      # variables y conjuntos (ver vars_rows)

  vtable <- reactive({
    vi <- vinfo()
    # «Ver solo estas» manda sobre los demás filtros (al tocar cualquiera de ellos se vuelve a la lista)
    s <- solo()
    if (!is.null(s)) return(vi[vi$clave %in% s, , drop = FALSE])
    if (any(vi$oculta)) {
      vis <- input$vis %||% "todas"
      if (vis == "visibles") vi <- vi[!vi$oculta, , drop = FALSE]
      if (vis == "ocultas") vi <- vi[vi$oculta, , drop = FALSE]
    }
    g <- vgroups(data())
    gf <- intersect(gfilter(), names(g))
    if (length(gf)) {
      sets <- mrsets(data())
      en_grupo <- function(k) vapply(seq_len(nrow(vi)), function(i) {
        if (!vi$es_mr[i]) return(vi$nombre[i] %in% g[[k]]$vars)
        s <- sets[[sub("^mr:", "", vi$clave[i])]]
        !is.null(s) && vg_tiene_set(g[[k]]$vars, s)
      }, logical(1))
      dentro <- lapply(gf, en_grupo)
      keep <- if (identical(input$gmode, "todos")) Reduce(`&`, dentro) else Reduce(`|`, dentro)
      vi <- vi[keep, , drop = FALSE]
    }
    vi
  })

  output$vars <- reactable::renderReactable({
    vi <- vtable()
    ps <- isolate(preselect())
    if (!is.null(ps)) isolate(preselect(NULL))
    pintadas <<- vi$clave
    hid <- vi$oculta
    es_mr <- vi$es_mr
    reactable_sort_memoria(reactable::reactable(
      vi[c("nombre", "etiqueta", "tipo", "valores", "perdidos", "grupos", "clave")],
      selection = "multiple", searchable = TRUE, highlight = TRUE,
      # la casilla marca la variable; el resto de la fila la abre en el editor (o, en un conjunto, su edición)
      onClick = reactable::JS(sprintf(
        "function(rowInfo, column) { if (column.id === '.selection') return;
           Shiny.setInputValue('%s', rowInfo.values.clave, {priority: 'event'}); }", ns("pick"))),
      defaultSelected = if (length(ps)) which(vi$clave %in% ps),
      pagination = nrow(vi) > 40, defaultPageSize = 40, compact = TRUE,
      language = reactable_es(),
      theme = reactable::reactableTheme(rowSelectedStyle = list(backgroundColor = "#EAF1FB")),
      rowClass = function(i) if (isTRUE(es_mr[i])) "c-mr-row",
      rowStyle = function(i) if (isTRUE(hid[i])) list(cursor = "pointer", color = "#6B6B6B") else list(cursor = "pointer"),
      columns = list(
        .selection = reactable::colDef(width = 38, headerStyle = list(background = "#F5F5F5")),
        clave = reactable::colDef(show = FALSE),
        nombre = reactable::colDef(name = t_("Nombre"), minWidth = 110,
                                   style = list(fontFamily = "ui-monospace, Menlo, monospace", fontSize = "13px"),
                                   # data-var: para marcar la fila de la variable abierta en el editor (caring.js)
                                   cell = function(v, i) span(`data-var` = vi$clave[i], v,
                                     if (isTRUE(hid[i])) tagList(" ", span(class = "c-chip warn", "oculta")))),
        etiqueta = reactable::colDef(name = t_("Etiqueta"), minWidth = 150),
        tipo = reactable::colDef(name = t_("Tipo"), minWidth = 95, cell = function(v) type_chip(v)),
        valores = reactable::colDef(name = t_("Valores"), minWidth = 120),
        # se pasa el número (para que ordene como número) y se formatea solo al mostrarlo
        perdidos = reactable::colDef(name = t_("Perdidos"), minWidth = 80, align = "right",
          cell = function(v) fmt_pct(v),
          style = function(v, i) if (vi$perdidos[i] > 0.05) list(color = "#B3261E") else NULL),
        grupos = reactable::colDef(name = t_("Grupos"), minWidth = 110, show = any(nzchar(vi$grupos)),
                                   style = list(fontSize = "12.5px", color = "#1F5FC4"))
      )
    ))
  })

  # un conjunto («mr:nombre») no se abre en el editor de variables: su edición la abre mod_datos_server()
  observeEvent(input$pick, if (!startsWith(input$pick, "mr:")) sel(input$pick))
  # la variable abierta en el editor se marca aparte de las elegidas con la casilla
  observeEvent(sel(), session$sendCustomMessage("caring-current-row", list(id = ns("vars"), name = sel() %||% "")),
               ignoreNULL = FALSE)

  marcadas <- reactive({                                # claves de las filas con la casilla: variables y conjuntos
    idx <- reactable::getReactableState("vars", "selected")
    vt <- vtable()
    if (!length(idx)) return(character())
    intersect(vt$clave[idx[idx <= nrow(vt)]], c(names(data()), vg_claves_mr(data())))
  })
  selected <- reactive(intersect(marcadas(), names(data())))        # solo las variables
  clear_sel <- function() reactable::updateReactable("vars", selected = NA)
  select_vars <- function(vs) {
    vt <- vtable()
    if (all(vs %in% vt$clave)) reactable::updateReactable("vars", selected = which(vt$clave %in% vs))
    else preselect(vs)
  }

  # Ver solo las marcadas -----------------------------------------------------------------------
  # Es un filtro de paso, sin guardar nada: las que se marcaron al pedirlo (desmarcar una no la quita de la vista).
  lista_entera <- function() {
    if (is.null(solo())) return()
    preselect(marcadas())                 # siguen marcadas al volver a la lista
    solo(NULL)
  }
  # Al cambiar los datos la tabla se dibuja de nuevo: las casillas y la lista reducida siguen con las mismas
  # variables. Los números de fila marcados se refieren a la tabla que está en pantalla (`pintadas`).
  claves_antes <- NULL
  pintadas <- character()
  observeEvent(data(), {
    ahora <- c(names(data()), vg_claves_mr(data()))
    if (!is.null(claves_antes)) {
      idx <- reactable::getReactableState("vars", "selected")
      marc <- if (length(idx)) pintadas[idx[idx <= length(pintadas)]]
      if (length(marc)) preselect(seguir_claves(marc, claves_antes, ahora, nuevas = FALSE))
      s <- solo()
      if (!is.null(s)) {
        s <- seguir_claves(s, claves_antes, ahora)
        solo(if (length(s)) s)
      }
    }
    claves_antes <<- ahora
  }, priority = 10)                                               # antes de volver a dibujar la tabla
  # cada proyecto empieza con la lista entera y sin nada marcado
  observeEvent(ctx$state$project_loaded, { claves_antes <<- NULL; solo(NULL) }, priority = 20)
  vis_antes <- "todas"
  observeEvent(input$vis, if (!identical(input$vis, vis_antes)) { vis_antes <<- input$vis; lista_entera() })
  observeEvent(input$gmode, lista_entera(), ignoreInit = TRUE)

  # Filtros -------------------------------------------------------------------------------------
  output$vfilters <- renderUI({
    d <- data()
    g <- vgroups(d)
    vi <- vinfo()                                  # las filas de la lista: variables y conjuntos
    nh <- sum(vi$oculta)
    gf <- intersect(gfilter(), names(g))
    if (!length(g) && !nh) return(NULL)
    chip <- function(k) {
      on <- k %in% gf
      tags$button(type = "button", class = paste("c-gchip", if (on) "on"), `aria-pressed` = if (on) "true" else "false",
                  onclick = sprintf("caringAction('%s', %s, 'toggle', event)", ns("gchip"), js_str(k)),
                  k, span(class = "n", length(g[[k]]$vars)))
    }
    div(class = "c-vfilters",
      if (nh) seg_radio(ns("vis"), label = t_("Mostrar"), selected = isolate(input$vis) %||% "todas",
                        c(stats::setNames("todas", t_("Todas (%s)", nrow(vi))),
                          stats::setNames("visibles", t_("Visibles (%s)", nrow(vi) - nh)),
                          stats::setNames("ocultas", t_("Ocultas (%s)", nh)))),
      if (length(g)) div(class = "c-gchips", role = "group", `aria-label` = t_("Filtrar por grupos"),
        span(class = "small-2", t_("Grupos:")), lapply(names(g), chip),
        if (length(gf) >= 2) seg_radio(ns("gmode"), label = t_("Combinar"), selected = isolate(input$gmode) %||% "alguno",
                                       t_n(c("En alguno" = "alguno", "En todos" = "todos"))),
        if (length(gf)) tags$a(href = "#", class = "small-2",
                               onclick = sprintf("caringAction('%s', '', 'clear', event)", ns("gchip")), t_("quitar el filtro")))
    )
  })

  observeEvent(input$gchip, {
    a <- input$gchip
    lista_entera()
    if (a$action == "clear") return(gfilter(character()))
    gf <- gfilter()
    gfilter(if (a$id %in% gf) setdiff(gf, a$id) else c(gf, a$id))
  })

  # Barra de acciones sobre la selección --------------------------------------------------------
  output$bulk <- renderUI({
    todo <- marcadas()
    filtrada <- !is.null(solo())          # con la lista reducida, la barra sigue aunque no quede nada marcado
    if (!length(todo) && !filtrada) return(NULL)
    s <- selected(); ms <- setdiff(todo, s)              # variables y conjuntos marcados
    d <- data()
    g <- vgroups(d)
    sets <- mrsets(d)[sub("^mr:", "", ms)]
    act <- function(a, id = "") sprintf("caringAction('%s', %s, '%s', event)", ns("bulk"), js_str(id), a)
    btn <- function(label, a, cls = "", aria = NULL) tags$button(type = "button", class = paste("btn btn-sm c-bulk-btn", cls),
                                                                 onclick = act(a), `aria-label` = aria, label)
    item <- function(label, a, id = "") tags$li(tags$a(class = "dropdown-item", href = "#", onclick = act(a, id), label))
    menu <- function(label, items) div(class = "dropdown",
      tags$button(class = "btn btn-sm c-bulk-btn dropdown-toggle", type = "button", `data-bs-toggle` = "dropdown",
                  `data-bs-popper-config` = '{"strategy":"fixed"}', label),
      tags$ul(class = "dropdown-menu", items))
    en <- names(g)[vapply(g, function(x) any(s %in% x$vars) || any(vapply(sets, function(set) vg_tiene_set(x$vars, set), TRUE)),
                          logical(1))]
    edit <- ctx$can_edit() && length(todo) > 0
    div(class = "c-bulk", role = "region", `aria-label` = t_("Acciones con las variables seleccionadas"),
      # qué se ve va junto al recuento; debajo, lo que se hace con las marcadas
      div(class = "c-bulk-head",
        span(class = "c-bulk-n", tags$strong(length(todo)), if (length(todo) == 1) t_(" seleccionada") else t_(" seleccionadas"),
             if (length(ms)) paste0(" (", length(ms), if (length(ms) == 1) t_(" conjunto)") else t_(" conjuntos)")),
             if (filtrada) paste0(t_(" · se muestran "), nrow(vtable()), t_(" de "), nrow(vinfo()))),
        if (filtrada) btn(t_("Ver todas"), "todas", "on") else if (length(todo) >= 2) btn(t_("Ver solo estas"), "solo")),
      div(class = "c-bulk-actions",
        if (edit) menu(t_("Añadir a un grupo"), tagList(
          lapply(names(g), function(k) item(k, "add", k)),
          if (length(g)) tags$li(tags$hr(class = "dropdown-divider")),
          item(t_("Nuevo grupo con estas variables…"), "newgroup"))),
        if (edit && length(en)) menu(t_("Quitar de un grupo"), lapply(en, function(k) item(k, "remove", k))),
        if (edit) btn(t_("Ocultar"), "hide"),
        if (edit && (any(s %in% hidden_vars(d)) || any(vapply(sets, mr_is_hidden, TRUE)))) btn(t_("Mostrar"), "show"),
        # las variables salen de los datos; de un conjunto se quita su definición (como «quitar» en su tarjeta)
        if (edit) btn(t_("Eliminar"), "drop", "c-bulk-danger"),
        if (length(todo) || filtrada) btn("✕", "clear", aria = t_("Quitar la selección"))))
  })

  observeEvent(input$bulk, {
    a <- input$bulk
    if (a$action == "clear") { solo(NULL); return(clear_sel()) }
    # ver unas u otras no cambia nada: vale también en los proyectos de solo lectura
    if (a$action == "solo") {
      todo <- marcadas()
      req(length(todo))
      preselect(todo)
      return(solo(todo))
    }
    if (a$action == "todas") return(lista_entera())
    if (ro()) return()
    todo <- marcadas()
    s <- selected(); ms <- setdiff(todo, s)
    req(length(todo))
    d <- data()
    g <- vgroups(d)
    switch(a$action,
      add = {
        req(a$id %in% names(g))
        g[[a$id]]$vars <- union(g[[a$id]]$vars, todo)
        if (set_groups(g)) showNotification(t_("Añadidas al grupo «%s».", a$id), type = "message")
      },
      remove = {
        req(a$id %in% names(g))
        quedan <- setdiff(g[[a$id]]$vars, todo)
        # un conjunto es del grupo mientras estén todas sus variables: al quitarlo salen también ellas
        for (set in mrsets(d)[sub("^mr:", "", ms)]) if (vg_tiene_set(quedan, set)) quedan <- setdiff(quedan, set$vars)
        g[[a$id]]$vars <- quedan
        if (set_groups(g)) showNotification(t_("Quitadas del grupo «%s».", a$id), type = "message")
      },
      newgroup = group_modal(vars = todo),
      hide = if (!length(s) || set_hidden(union(hidden_vars(d), s))) {
        set_sets_hidden(ms, TRUE)
        showNotification(t_("Ocultas: siguen en los datos, pero no se ofrecen en los análisis."), type = "message")
      },
      show = {
        if (any(s %in% hidden_vars(d))) set_hidden(setdiff(hidden_vars(d), s))
        set_sets_hidden(ms, FALSE)
      },
      drop = {
        quitar <- sub("^mr:", "", ms)
        nc <- length(quitar)
        session$userData$drop_many <- list(vars = s, sets = quitar)
        showModal(modalDialog(easyClose = TRUE,
          title = if (!nc) t_("Eliminar variables")
                  else if (length(s)) { if (nc == 1) t_("Eliminar variables y conjunto") else t_("Eliminar variables y conjuntos") }
                  else if (nc == 1) t_("Eliminar conjunto") else t_("Eliminar conjuntos"),
          if (length(s)) p(length(s), if (length(s) == 1) t_(" variable dejará") else t_(" variables dejarán"), t_(" de estar en los datos: "),
            tags$strong(paste(utils::head(s, 8), collapse = ", "), .noWS = "after"), paste0(if (length(s) > 8) "…", ".")),
          if (nc) p(if (nc == 1) t_("Se quitará el conjunto ") else t_("Se quitarán %s conjuntos: ", nc),
            tags$strong(paste0("m.", utils::head(quitar, 8), collapse = ", "), .noWS = "after"),
            paste0(if (nc > 8) "…", ". ",
                   if (nc == 1) {
                     if (length(s)) t_("Las variables que lo forman no se borran, salvo las que hayas marcado.")
                     else t_("Las variables que lo forman no se borran.")
                   } else if (length(s)) t_("Las variables que los forman no se borran, salvo las que hayas marcado.")
                   else t_("Las variables que los forman no se borran."))),
          p(class = "c-hint", if (length(s)) t_("Si solo quieres que no aparezcan en las listas de los análisis, usa «Ocultar». "),
            if (nc + (length(s) > 0) == 1) t_("Se puede recuperar quitando este paso del historial.")
            else t_("Se puede recuperar quitando estos pasos del historial.")),
          footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("drop_many_ok"), t_("Eliminar"), class = "btn-danger-c"))))
      })
  })

  observeEvent(input$drop_many_ok, {
    x <- session$userData$drop_many
    removeModal()
    req(length(x$vars) || length(x$sets))
    # primero los conjuntos: al eliminar variables, uno puede quedarse sin ellas y desaparecer solo
    for (n in intersect(x$sets, names(mrsets(data())))) ctx$add_step(list(op = "mrset_drop", name = n))
    if (length(x$vars) && ctx$add_step(list(op = "drop", vars = x$vars)) && isTRUE(sel() %in% x$vars)) sel(NULL)
  })

  # Grupos ---------------------------------------------------------------------------------------
  output$vgroups_ui <- renderUI({
    d <- data()
    g <- vgroups(d)
    h <- hidden_vars(d)
    gf <- gfilter()
    edit <- ctx$can_edit()
    sug <- if (edit) vgroup_suggest(d, proj$recipe, proj$dir) else list()
    link <- function(label, k, a, aria = NULL) tags$a(href = "#", `aria-label` = aria,
      onclick = sprintf("caringAction('%s', %s, '%s', event)", ns("vg_action"), js_str(k), a), label)
    tagList(
      div(class = "d-flex justify-content-between align-items-center",
        tags$h2(t_("Grupos de variables")),
        if (edit) actionLink(ns("vg_new"), t_("+ Nuevo grupo"))),
      if (!length(g)) p(class = "c-hint", t_("Reúne las variables que van juntas para filtrarlas en esta lista y elegirlas de una vez "),
                        t_("en Tablas, Análisis y las herramientas. Una variable puede estar en varios grupos.")),
      if (length(g)) tags$ul(class = "list-unstyled mb-2", lapply(names(g), function(k) {
        vs <- g[[k]]$vars
        vv <- intersect(vs, names(d)); ms <- setdiff(vs, vv)           # variables y conjuntos del grupo
        oc <- length(vs) && all(vv %in% h) && all(vapply(mrsets(d)[sub("^mr:", "", ms)], mr_is_hidden, TRUE))
        cuantos <- paste(c(if (length(vv) || !length(ms)) paste(length(vv), if (length(vv) == 1) "variable" else "variables"),
                           if (length(ms)) paste(length(ms), if (length(ms) == 1) t_("conjunto") else t_("conjuntos"))), collapse = t_(" y "))
        tags$li(class = "c-vg-item",
          div(class = "d-flex justify-content-between align-items-start gap-2",
            div(tags$strong(k), span(class = "small-2", paste0(" · ", cuantos, if (oc) t_(" · ocultas")))),
            div(class = "c-vg-acts small-2",
              link(if (k %in% gf) t_("filtrando") else t_("filtrar"), k, "filter", paste(t_("Filtrar la lista por"), k)),
              link(t_("seleccionar"), k, "select", paste(t_("Seleccionar las variables de"), k)),
              if (edit) link(if (oc) "mostrar" else "ocultar", k, if (oc) "show" else "hide"),
              if (edit) link(t_("editar"), k, "edit", paste(t_("Editar el grupo"), k)),
              if (edit) link(t_("quitar"), k, "drop", paste(t_("Quitar el grupo"), k)))),
          div(class = "small-2 c-vg-vars", paste(utils::head(sub("^mr:", "m.", vs), 12), collapse = ", "),
              if (length(vs) > 12) ", …"))
      })),
      if (length(sug)) tags$details(class = "c-mr-sug mt-2",
        tags$summary(tags$strong(t_("Grupos propuestos")), paste0(" (", length(sug), ")")),
        tags$ul(class = "list-unstyled mb-0 mt-2", lapply(seq_along(sug), function(i) {
          x <- sug[[i]]
          tags$li(class = "d-flex justify-content-between align-items-center gap-2 mt-1",
            span(tags$strong(x$name), paste0(" · ", length(x$vars), t_(" variables"))),
            tags$a(href = "#", onclick = sprintf("caringAction('%s', '%d', 'suggest', event)", ns("vg_action"), i), "crear"))
        })))
    )
  })

  observeEvent(input$vg_action, {
    a <- input$vg_action
    d <- data()
    g <- vgroups(d)
    if (a$action == "filter") {
      lista_entera()
      gf <- gfilter()
      return(gfilter(if (a$id %in% gf) setdiff(gf, a$id) else c(gf, a$id)))
    }
    if (a$action == "select") {
      req(a$id %in% names(g))
      vs <- g[[a$id]]$vars
      # si la tabla se va a dibujar de nuevo, las casillas van con ella
      if (!identical(gfilter(), a$id) || !is.null(solo())) { preselect(vs); solo(NULL); gfilter(a$id) } else select_vars(vs)
      return()
    }
    if (ro()) return()
    switch(a$action,
      hide = {
        vs <- g[[a$id]]$vars
        if (!any(vs %in% names(d)) || set_hidden(union(hidden_vars(d), vs))) set_sets_hidden(setdiff(vs, names(d)), TRUE)
      },
      show = {
        vs <- g[[a$id]]$vars
        if (any(vs %in% names(d))) set_hidden(setdiff(hidden_vars(d), vs))
        set_sets_hidden(setdiff(vs, names(d)), FALSE)
      },
      edit = group_modal(a$id, g[[a$id]]$vars, old = a$id),
      drop = { g[[a$id]] <- NULL; if (set_groups(g)) gfilter(setdiff(gfilter(), a$id)) },
      suggest = {
        sug <- vgroup_suggest(d, proj$recipe, proj$dir)
        i <- as.integer(a$id)
        req(i >= 1, i <= length(sug))
        group_modal(sug[[i]]$name, sug[[i]]$vars)
      })
  })

  # el nombre de un grupo es para leerlo: se propone lo que comparten las etiquetas y, si no, los nombres
  vg_propuesta <- proponer_al_elegir(input, session, "vg_vars", "vg_name", NULL, function(vs) {
    d <- data(); p <- propuesta_nombre_etiqueta(d, vs, usados = names(vgroups(d)))
    list(name = if (nzchar(p$label)) nombre_libre(p$label, names(vgroups(d))) else p$name)
  })
  group_modal <- function(name = "", vars = character(), old = NULL) {
    d <- data()
    if (!nzchar(name)) name <- vg_propuesta(vars)$name
    session$userData$vg_old <- old
    showModal(modalDialog(title = if (is.null(old)) t_("Nuevo grupo de variables") else t_("Editar el grupo"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Un grupo no cambia los datos: sirve para encontrar y elegir juntas las variables que van juntas. "),
        t_("Una variable puede estar en varios grupos. Queda en el historial y se puede quitar.")),
      p(class = "c-hint", t_("El orden en que queden aquí (puedes arrastrarlas) es el que tendrán al añadir el grupo a un análisis.")),
      textInput(ns("vg_name"), t_("Nombre del grupo"), value = name, placeholder = t_("Sociodemográficas")),
      selectizeInput(ns("vg_vars"), if (length(mrsets(d))) t_("Variables y conjuntos de respuesta múltiple") else t_("Variables"),
                     choices = elegidas_primero(grupo_opciones(d), vars), selected = vars,
                     multiple = TRUE, width = "100%", options = opciones_ordenadas(t_("Elige las variables…"))),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("vg_save"), t_("Guardar"), class = "btn-primary"))))
  }
  observeEvent(input$vg_new, { if (!ro()) group_modal(vars = marcadas()) })
  session$userData$abrir_grupo <- function(name, vars) if (!ro()) group_modal(name = name, vars = vars)   # para Baterías

  observeEvent(input$vg_save, {
    nm <- trimws(input$vg_name %||% "")
    vs <- input$vg_vars
    g <- vgroups(data())
    old <- session$userData$vg_old
    if (!nzchar(nm)) return(showNotification(t_("Ponle un nombre al grupo."), type = "error"))
    if (nm %in% setdiff(names(g), old)) return(showNotification(t_("Ya hay un grupo con ese nombre."), type = "error"))
    if (!length(vs)) return(showNotification(t_("Elige al menos una variable."), type = "error"))
    nuevo <- list(name = nm, vars = vs)
    if (!is.null(old) && old %in% names(g)) {
      pos <- match(old, names(g)); g[[pos]] <- nuevo; names(g)[pos] <- nm
    } else g[[nm]] <- nuevo
    if (set_groups(g)) {
      removeModal()
      if (!is.null(old) && old %in% gfilter()) gfilter(c(setdiff(gfilter(), old), nm))
    }
  })

  # Renombrar con expresión regular -------------------------------------------------------------
  rx_presets <- list(
    list(id = "prefijo", label = t_("Quitar un prefijo (P_)"), pat = "^[[:alpha:]]+_", rep = ""),
    list(id = "sufijo", label = t_("Añadir un sufijo (_r)"), pat = "$", rep = "_r"),
    list(id = "minus", label = t_("minúsculas"), pat = "^(.+)$", rep = "\\L$1"),
    list(id = "mayus", label = t_("MAYÚSCULAS"), pat = "^(.+)$", rep = "\\U$1"),
    list(id = "simbolos", label = t_("Cambiar símbolos por _"), pat = "[^[:alnum:]_.]+", rep = "_"))

  # las seleccionadas al abrir la ventana; reactivo, para que al abrirla con otras se vuelva a calcular
  rx_sel <- reactiveVal(character())

  regex_modal <- function(scope = "all", sel_vars = character()) {
    d <- data()
    g <- vgroups(d)
    rx_sel(sel_vars)
    scopes <- c(stats::setNames("all", t_("Todas las variables")))
    if (length(hidden_vars(d))) scopes <- c(scopes, stats::setNames("visible", t_("Las visibles")))
    if (length(sel_vars)) scopes <- c(scopes, stats::setNames("sel", t_("Las seleccionadas (%s)", length(sel_vars))))
    if (length(g)) scopes <- c(scopes, stats::setNames("group", t_("Las de un grupo")))
    showModal(modalDialog(title = t_("Renombrar variables con una expresión regular"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Escribe qué buscar en los nombres y por qué cambiarlo; antes de aplicar verás cómo quedan. "),
        t_("En la sustitución, "), tags$code("$1"), ", ", tags$code("$2"), t_("… recogen lo que va entre paréntesis; "),
        tags$code("\\U$1"), t_(" lo pasa a mayúsculas y "), tags$code("\\L$1"), t_(" a minúsculas.")),
      div(class = "c-presets", span(class = "small-2", t_("Atajos:")),
        lapply(rx_presets, function(p) tags$button(type = "button", class = "btn btn-light-c btn-sm",
          onclick = sprintf("caringAction('%s', '%s', 'preset', event)", ns("rx_preset"), p$id), p$label))),
      div(class = "row",
        div(class = "col-md-6", textInput(ns("rx_pat"), t_("Buscar"), placeholder = "^P([0-9]+)", width = "100%")),
        div(class = "col-md-6", textInput(ns("rx_rep"), t_("Sustituir por"), placeholder = t_("pregunta_$1"), width = "100%"))),
      div(class = "d-flex flex-wrap gap-3",
        checkboxInput(ns("rx_all"), t_("Todas las coincidencias de cada nombre"), TRUE),
        checkboxInput(ns("rx_case"), t_("Sin distinguir mayúsculas y minúsculas"), FALSE)),
      radioButtons(ns("rx_scope"), t_("Aplicar a"), choices = scopes, selected = if (scope %in% scopes) scope else "all", inline = TRUE),
      if (length(g)) conditionalPanel("input.rx_scope == 'group'", ns = ns, selectInput(ns("rx_group"), t_("Grupo"), names(g))),
      uiOutput(ns("rx_preview")),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("rx_apply"), t_("Renombrar"), class = "btn-primary"))))
  }

  observeEvent(input$rx_preset, {
    p <- Filter(function(x) x$id == input$rx_preset$id, rx_presets)[[1]]
    updateTextInput(session, "rx_pat", value = p$pat)
    updateTextInput(session, "rx_rep", value = p$rep)
  })

  rx_targets <- reactive({
    d <- data()
    switch(input$rx_scope %||% "all",
      visible = shown_vars(d),
      sel = intersect(names(d), rx_sel()),
      group = intersect(vgroup_vars(d, input$rx_group %||% ""), names(d)),
      names(d))
  })

  rx_result <- reactive({
    pat <- input$rx_pat %||% ""
    if (!nzchar(pat)) return(list(state = "empty"))
    m <- regex_rename_preview(rx_targets(), pat, input$rx_rep %||% "", isTRUE(input$rx_all), isTRUE(input$rx_case))
    if (is.null(m)) return(list(state = "bad"))
    cambia <- m[m != names(m)]
    list(state = "ok", map = cambia, problems = rename_problems(names(data()), cambia))
  })

  output$rx_preview <- renderUI({
    r <- rx_result()
    if (r$state == "empty") return(p(class = "c-hint", t_("Escribe una expresión para ver los cambios."),
      if (identical(input$rx_scope, "sel")) paste0(t_(" Se aplicará a: "), paste(rx_targets(), collapse = ", "), ".")))
    if (r$state == "bad") return(div(class = "c-msg-error", t_("La expresión no es válida.")))
    if (!length(r$map)) return(p(class = "c-hint", t_("Ningún nombre cambia con esta expresión.")))
    n <- length(r$map); mal <- sum(nzchar(r$problems))
    filas <- utils::head(seq_len(n), 200)
    tagList(
      div(class = if (mal) "c-msg-error mb-2" else "c-stats mb-2",
          n, if (n == 1) t_(" variable cambia de nombre") else t_(" variables cambian de nombre"),
          if (mal) paste0(" · ", mal, if (mal == 1) t_(" nombre no sirve") else t_(" nombres no sirven"), t_(": corrígelos antes de aplicar"))),
      div(class = "c-rx-list", tags$table(class = "c-rx-table",
        tags$thead(tags$tr(tags$th(t_("Ahora")), tags$th(""), tags$th(t_("Quedará")))),
        tags$tbody(lapply(filas, function(i) tags$tr(class = if (nzchar(r$problems[i])) "bad",
          tags$td(tags$code(names(r$map)[i])), tags$td("→"),
          tags$td(tags$code(r$map[[i]]), if (nzchar(r$problems[i])) span(class = "c-rx-why", r$problems[i]))))))),
      if (n > 200) p(class = "c-hint", t_("Se muestran los 200 primeros.")))
  })

  observeEvent(input$rx_apply, {
    r <- rx_result()
    if (r$state != "ok" || !length(r$map)) return(showNotification(t_("No hay ningún nombre que cambiar."), type = "error"))
    if (any(nzchar(r$problems))) return(showNotification(t_("Hay nombres que no sirven: corrígelos antes de aplicar."), type = "error"))
    actual <- sel()
    ok <- ctx$add_step(list(op = "rename_many", map = as.list(r$map),
                            pattern = input$rx_pat, replacement = input$rx_rep %||% ""))
    if (ok) {
      removeModal()
      if (isTRUE(actual %in% names(r$map))) sel(r$map[[actual]])
      showNotification(paste(length(r$map), if (length(r$map) == 1) t_("variable renombrada.") else t_("variables renombradas.")), type = "message")
    }
  })

  # Ordenar ----------------------------------------------------------------------------------------
  ord <- reactiveVal(NULL)                 # lo que hay en la ventana: todas, o solo las seleccionadas
  ord_how <- reactiveVal("a mano")
  ord_sel <- character()                   # las seleccionadas al abrirla: con dos o más se pueden ordenar entre sí
  ord_todo <- character()                  # el orden de todas tal como va quedando

  observeEvent(input$t_order, {
    if (ro()) return()
    d <- data()
    s <- intersect(names(d), selected())
    n <- length(s)
    ord_sel <<- s; ord_todo <<- names(d)
    ord(NULL); ord(if (n >= 2) s else names(d)); ord_how("a mano")
    showModal(modalDialog(title = t_("Ordenar las variables"), size = "l", easyClose = TRUE,
      p(class = "c-hint", t_("Arrastra las variables a su sitio o usa un orden rápido. Es el orden de las listas de variables "),
        t_("y el de los datos al exportarlos.")),
      if (n >= 2) radioButtons(ns("ord_scope"), t_("Ordenar"), selected = "sel", inline = TRUE,
        choices = stats::setNames(c("sel", "all"), c(t_("Las seleccionadas (%s) entre sí; las demás no se mueven", n), t_("Todas")))),
      div(class = "d-flex flex-wrap gap-2 mb-3",
        actionButton(ns("ord_az"), "A → Z", class = "btn-light-c btn-sm"),
        actionButton(ns("ord_za"), "Z → A", class = "btn-light-c btn-sm"),
        actionButton(ns("ord_orig"), t_("Orden del archivo"), class = "btn-light-c btn-sm"),
        if (length(vgroups(d))) actionButton(ns("ord_groups"), t_("Por grupos"), class = "btn-light-c btn-sm")),
      div(class = "d-flex flex-wrap gap-2 align-items-end mb-2",
        div(style = "flex:1; min-width:240px", textInput(ns("ord_rx"),
          if (!n) t_("Mover las que coinciden con estas expresiones (separadas por comas, en ese orden)")
          else paste0(t_("Llevar al principio o al final "), if (n == 1) t_("la seleccionada") else t_("las %s seleccionadas", n),
                      t_(", o las que coincidan con estas expresiones (separadas por comas)")),
          placeholder = if (n) t_("vacío: las seleccionadas") else "^P1, ^P2, _r$", width = "100%")),
        div(class = "mb-3 d-flex gap-2",
          actionButton(ns("ord_rx_top"), t_("Al principio"), class = "btn-light-c btn-sm"),
          actionButton(ns("ord_rx_bottom"), t_("Al final"), class = "btn-light-c btn-sm"))),
      uiOutput(ns("ord_list")),
      footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("ord_save"), t_("Guardar el orden"), class = "btn-primary"))))
  })

  output$ord_list <- renderUI({
    o <- ord()
    req(o)
    d <- data()
    o <- intersect(o, names(d))
    div(class = "c-ord-list",
      sortable::rank_list(text = NULL, input_id = ns("ord_items"),
        labels = stats::setNames(lapply(o, function(v) {
          l <- var_label(d, v)
          tagList(tags$code(v), if (!identical(l, v)) span(class = "small-2", " ", l))
        }), o)))
  })

  # lo arrastrado; si no es de las que hay en la ventana (se acaba de cambiar cuáles), lo que se le puso
  ord_current <- function() { o <- input$ord_items; if (length(o) && setequal(o, ord())) o else ord() }
  # el orden de todas con lo que hay en la ventana: si son solo algunas, se reparten los sitios que ya ocupaban
  ord_entero <- function() { o <- ord_todo; v <- ord_current(); o[o %in% v] <- v; o }
  observeEvent(input$ord_scope, {
    ord_todo <<- ord_entero()              # lo ya hecho se conserva al cambiar lo que se ve
    ord(NULL); ord(if (identical(input$ord_scope, "sel") && length(ord_sel) >= 2) ord_todo[ord_todo %in% ord_sel] else ord_todo)
  }, ignoreInit = TRUE)
  quick_order <- function(how, label, ...) {
    r <- tryCatch(order_by(data(), how, v = ord_current(), ...), error = function(e) e)
    if (inherits(r, "error")) return(showNotification(conditionMessage(r), type = "error"))
    ord(NULL); ord(r); ord_how(label)
  }
  observeEvent(input$ord_az, quick_order("az", "A → Z"))
  observeEvent(input$ord_za, quick_order("za", "Z → A"))
  observeEvent(input$ord_orig, quick_order("original", "orden del archivo", original = names(proj$original)))
  observeEvent(input$ord_groups, quick_order("groups", "por grupos"))
  # sin expresiones y con variables seleccionadas, son ellas las que van al principio o al final
  mover <- function(top) {
    if (nzchar(trimws(input$ord_rx %||% "")) || !length(ord_sel))
      return(quick_order("regex", "por expresiones", patterns = input$ord_rx, top = top))
    o <- ord_entero()
    m <- o[o %in% ord_sel]
    ord_todo <<- if (top) c(m, setdiff(o, m)) else c(setdiff(o, m), m)
    ord(NULL); ord(ord_todo)                                       # se ven todas, con ellas ya en su sitio
    ord_how(if (top) "seleccionadas al principio" else "seleccionadas al final")
    if (length(ord_sel) >= 2) updateRadioButtons(session, "ord_scope", selected = "all")
  }
  observeEvent(input$ord_rx_top, mover(TRUE))
  observeEvent(input$ord_rx_bottom, mover(FALSE))

  observeEvent(input$ord_save, {
    d <- data()
    o <- intersect(ord_entero(), names(d))
    if (identical(o, names(d))) { removeModal(); return(showNotification(t_("El orden no ha cambiado."), type = "message")) }
    how <- if (identical(ord_current(), ord())) ord_how() else "a mano"
    if (length(ord()) < length(o) && !startsWith(how, "seleccionadas")) how <- paste0(how, ", entre ", length(ord()), " seleccionadas")  # en español: se traduce al mostrarlo
    if (ctx$add_step(list(op = "order", vars = o, how = how))) removeModal()
  })

  observeEvent(input$t_regex, { if (!ro()) regex_modal(if (length(selected())) "sel" else "all", selected()) })

  list(selected = selected)
}
