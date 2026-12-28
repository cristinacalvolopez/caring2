# Paso 1 · Datos ------------------------------------------------------------------------

mod_datos_ui <- function(id) {
  ns <- NS(id)
  div(class = "c-main",
    div(class = "c-page-title",
      div(tags$h1(t_("Datos")), div(class = "text-2", textOutput(ns("summary"), inline = TRUE))),
      seg_radio(ns("view"), label = t_("Vista de los datos"), t_n(datos_vistas))
    ),
    conditionalPanel("input.view == 'variables'", ns = ns,
      div(class = "row g-4",
        div(class = "col-lg-7",
          div(class = "c-card",
            div(class = "d-flex flex-wrap gap-2 justify-content-between align-items-center",
                style = "padding:12px 16px; border-bottom:1px solid #E3E3E3",
              span(class = "c-hint", t_("Pulsa una variable para editarla; marca la casilla para elegir varias. "),
                   t_("Las filas «m.» son conjuntos de respuesta múltiple.")),
              div(class = "d-flex flex-wrap gap-2",
                actionButton(ns("new_mr"), t_("+ Conjunto de respuesta múltiple"), class = "btn-outline-primary"),
                datos_tools_menu(ns),
                actionButton(ns("new_var"), t_("+ Nueva variable"), class = "btn-primary"))),
            uiOutput(ns("label_notice")),
            datos_vars_ui(ns),
            div(class = "c-rows-kbd", style = "padding:4px 8px 8px", reactable::reactableOutput(ns("vars")))
          )
        ),
        div(class = "col-lg-5",
          # Columna flotante: acompaña al usuario mientras recorre la lista de variables
          div(class = "c-sticky-col",
            div(class = "c-card c-card-pad mb-4", uiOutput(ns("editor"))),
            div(class = "c-card c-card-pad mb-4 c-vgroups-card", uiOutput(ns("vgroups_ui"))),
            div(class = "c-card c-card-pad mb-4", uiOutput(ns("mrsets_ui"))),
            div(class = "c-card c-card-pad c-history",
              div(class = "d-flex justify-content-between align-items-center mb-2",
                tags$h2(t_("Historial")),
                downloadLink(ns("dl_script"), t_("Descargar script R"))),
              uiOutput(ns("history"))))
        )
      )
    ),
    conditionalPanel("input.view == 'casos'", ns = ns,
      div(class = "c-card c-card-pad",
        uiOutput(ns("cases_note")),
        reactable::reactableOutput(ns("cases")))
    ),
    conditionalPanel("input.view == 'revisar'", ns = ns, datos_review_ui(ns)),
    conditionalPanel("input.view == 'filtro'", ns = ns,
      div(class = "row g-4",
        div(class = "col-lg-7",
          div(class = "c-card c-card-pad",
            tags$h2(t_("Quedarse solo con algunos casos")),
            p(class = "c-hint", t_("Escribe una condición. Los casos que no la cumplan no se usarán en los análisis (el archivo original no se modifica).")),
            textInput(ns("filter_expr"), t_("Condición"), placeholder = "edad >= 18 & genero == \"Mujer\""),
            uiOutput(ns("filter_preview")),
            actionButton(ns("filter_apply"), t_("Aplicar filtro"), class = "btn-primary"),
            tags$hr(),
            formula_help())),
        div(class = "col-lg-5",
          div(class = "c-card c-card-pad",
            tags$h2(t_("Filtros activos")),
            uiOutput(ns("filters"))))
      )
    )
  )
}

# Dos botones para pasar a la variable anterior o a la siguiente de la lista. El recorrido lo hace caring.js
# con el estado de la tabla (orden y búsqueda tal como se ven): por las variables de la lista o, si hay dos o
# más marcadas con la casilla, solo por las marcadas. Los botones se activan o desactivan allí; el texto del
# centro dice en qué posición está la abierta.
var_nav_ui <- function(ns, v) {
  boton <- function(dir, texto, etiqueta) tags$button(type = "button", class = "btn btn-sm c-bulk-btn c-vnav-btn",
                                                      `data-dir` = dir, `aria-label` = etiqueta, title = etiqueta, texto)
  div(class = "c-vnav", role = "group", `aria-label` = t_("Pasar a otra variable"),
      `data-table` = ns("vars"), `data-pick` = ns("pick"), `data-var` = v,
      boton("-1", "‹", t_("Variable anterior")),
      span(class = "c-vnav-pos small-2", `aria-live` = "polite"),
      boton("1", "›", t_("Variable siguiente")))
}

catlabels_ui <- function(ns, x) {
  lv <- levels(x)
  if (length(lv) > 60) return(p(class = "c-hint", t_("Esta variable tiene demasiadas categorías (%s) para editarlas una a una. Recodifícala antes.", length(lv))))
  n <- tabulate(as.integer(x), nbins = length(lv))      # por posición: admite categorías vacías o NA
  tagList(
    p(class = "c-hint", t_("Cambia el texto de cada categoría. Si dos categorías quedan con la misma etiqueta, se unen en una.")),
    div(class = "c-label-grid",
      lapply(seq_along(lv), function(i) div(class = "c-label-row",
        span(class = "small-2", fmt_int(n[i]), t_(" casos")),
        textInput(ns(paste0("cat_", i)), NULL, value = if (is.na(lv[i])) "" else lv[i], width = "100%")))),
    actionButton(ns("save_cats"), t_("Guardar etiquetas"), class = "btn-primary"))
}

formula_help <- function() {
  tags$details(
    tags$summary(class = "text-primary", style = "cursor:pointer", t_("Ayuda para escribir fórmulas y condiciones")),
    div(class = "c-hint", style = "margin-top:8px",
      tags$ul(
        tags$li(tags$code("edad >= 18"), t_(" · comparaciones: "), tags$code("== != < > <= >=")),
        tags$li(tags$code("genero == \"Mujer\" & internet == \"Sí\""), t_(" · y ("), tags$code("&"), t_("), o ("), tags$code("|"), t_("), no ("), tags$code("!"), ")"),
        tags$li(tags$code("region %in% c(\"Norte\", \"Sur\")"), t_(" · pertenece a una lista")),
        tags$li(tags$code("!is.na(ingresos)"), t_(" · sin valor perdido")),
        tags$li(tags$code("log(ingresos)"), ", ", tags$code("sqrt()"), ", ", tags$code("round(x, 1)"), ", ", tags$code("abs()")),
        tags$li(tags$code("ifelse(edad < 30, \"Joven\", \"Adulto\")"), t_(" · condicional")),
        tags$li(tags$code("rowMeans(cbind(p1, p2, p3))"), t_(" · media de varias variables")),
        tags$li(tags$code("(x - mean(x)) / sd(x)"), t_(" · tipificar (las medias ignoran los perdidos)")),
        tags$li(tags$code("ntiles(ingresos, 4)"), t_(" · cuartiles: grupos con el mismo número de casos (3 terciles, 5 quintiles, "),
                t_("10 deciles). Por percentiles: "), tags$code("ntiles(ingresos, c(0.2, 0.8))"),
                t_(" (tres grupos: 20%, 60% y 20%). Con pesos: "), tags$code("ntiles(ingresos, 4, peso)"), t_(". Para quedarse con un grupo: "),
                tags$code("as.numeric(ntiles(ingresos, 4)) == 4"))
      ),
      p(t_("Los textos van entre comillas. Las categorías se escriben tal como aparecen en la lista."))
    )
  )
}

mod_datos_server <- function(id, ctx) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    data <- ctx$data
    proj <- ctx$proj
    sel <- reactiveVal(NULL)

    output$summary <- renderText({
      d <- data()
      paste0(proj$info$archivo, " · ", fmt_int(nrow(d)), t_(" casos · "), ncol(d), t_(" variables"),
             if (length(proj$recipe)) paste0(" · ", length(proj$recipe), t_(" cambios")) else "")
    })

    # Lista de variables, selección de varias, grupos, ocultas, renombrar y ordenar (R/mod_datos_vars.R)
    vars_ctx <- datos_vars_server(input, output, session, ctx, sel)
    datos_tools_server(input, output, session, ctx, sel, marcadas = vars_ctx$selected)

    # Editor de variable -------------------------------------------------------------
    output$editor <- renderUI({
      v <- sel()
      d <- data()
      if (is.null(v) || !v %in% names(d)) {
        return(div(class = "c-empty", style = "padding:40px 10px",
          tags$h2(t_("Editar variable")),
          p(t_("Elige una variable de la lista para renombrarla, recodificarla, marcar perdidos o cambiar su tipo."))))
      }
      x <- d[[v]]
      ro <- !ctx$can_edit()
      # Al pasar a otra variable se queda en la pestaña en que estaba (Tipo, Perdidos…), si esa variable la tiene
      # (Categorías solo existe en las categóricas); si no, abre la primera.
      pestanas <- c("nombre", if (is.factor(x)) "cats", "recode", "missing", "type")
      pestana <- isolate(input$etab)
      pestana <- if (isTRUE(pestana %in% pestanas)) pestana
      tagList(
        div(class = "d-flex justify-content-between align-items-center gap-2",
          span(class = "small-2", t_("Editar variable")), var_nav_ui(ns, v)),
        tags$h2(var_label(d, v), span(class = "small-2", style = "font-weight:400", paste0(" (", v, ")"))),
        if (ro) div(class = "alert alert-info", t_("Proyecto de solo lectura: no puedes hacer cambios.")),
        div(class = "c-edit-tabs",
          bslib::navset_underline(id = ns("etab"), selected = pestana,
            bslib::nav_panel(t_("Renombrar"), value = "nombre", div(style = "padding-top:14px",
              textInput(ns("new_name"), t_("Nombre (sin espacios)"), value = v),
              textInput(ns("new_label"), t_("Etiqueta"), value = attr(x, "label", exact = TRUE) %||% "",
                        placeholder = paste(t_("Sin etiqueta · propuesta:"), humanize_name(v))),
              div(class = "d-flex justify-content-between",
                actionButton(ns("save_name"), t_("Guardar"), class = "btn-primary"),
                actionButton(ns("drop_var"), t_("Eliminar variable"), class = "btn-danger-c")))),
            if (is.factor(x)) bslib::nav_panel(t_("Categorías"), value = "cats",
              div(style = "padding-top:14px", catlabels_ui(ns, x))),
            bslib::nav_panel(if (is.numeric(x)) t_("Tramos") else t_("Recodificar"), value = "recode",
              div(style = "padding-top:14px", recode_ui(ns, d, v))),
            bslib::nav_panel(t_("Perdidos"), value = "missing",
              div(style = "padding-top:14px", missing_ui(ns, x, missing_marked(proj$recipe, v, is.factor(x))))),
            bslib::nav_panel(t_("Tipo"), value = "type",
              div(style = "padding-top:14px", type_ui(ns, x)))
          )
        )
      )
    })

    recode_niveles <- reactive({
      v <- sel(); d <- data()
      req(v, v %in% names(d), is.factor(d[[v]]))
      levels(d[[v]])
    })
    recode_grupos <- grupos_categorias_server(input, output, session, "", recode_niveles, "recode_groups")

    # puntos de corte propuestos (sin los códigos de no respuesta, 98, 99…)
    for (modo in c("iguales", "cuantiles", "redondos")) local({
      m <- modo
      observeEvent(input[[paste0("cut_", m)]], {
        v <- sel(); d <- data(); req(v, is.numeric(d[[v]]))
        n <- input$cut_n; if (is.null(n) || is.na(n)) n <- 4
        updateTextInput(session, "cuts", value = paste(fmt_cortes(cortes_auto(d[[v]], max(2, min(20, n)), m)), collapse = "; "))
      })
    })
    output$cut_hist <- renderPlot({
      v <- sel(); d <- data(); req(v, is.numeric(d[[v]]))
      x <- d[[v]]; x <- x[!is.na(x) & !x %in% suspicious_codes(x)]; req(length(x) > 1)
      op <- graphics::par(mar = c(2.5, 2.5, 0.3, 0.3), mgp = c(1.5, 0.5, 0), cex = 0.8); on.exit(graphics::par(op))
      graphics::hist(x, breaks = 30, main = NULL, xlab = NULL, ylab = t_("Casos"), col = "#BFD3F5", border = "white")
      br <- parse_numbers(input$cuts)
      if (length(br)) graphics::abline(v = br, col = "#236CDB", lwd = 2)
    })
    output$cut_preview <- renderUI({
      v <- sel(); d <- data()
      req(v, is.numeric(d[[v]]))
      br <- parse_numbers(input$cuts)
      if (!length(br)) return(p(class = "c-hint", t_("Escribe al menos un punto de corte.")))
      tmp <- nombre_libre("vista_previa", names(d))      # «.tmp» no es un nombre válido: la vista previa no salía
      st <- tryCatch(apply_step(d, list(op = "cut", var = v, to = tmp, breaks = br)), error = function(e) NULL)
      if (is.null(st)) return(NULL)
      tb <- table(st[[tmp]], useNA = "no")
      html_table(data.frame(Tramo = names(tb), Casos = fmt_int(as.integer(tb)), `%` = fmt_pct(as.integer(tb) / max(1, sum(tb)), 1),
                            check.names = FALSE))
    })

    observeEvent(input$save_name, {
      v <- sel(); d <- data()
      ok <- TRUE
      nl <- trimws(input$new_label %||% "")
      if (!identical(nl, attr(d[[v]], "label", exact = TRUE) %||% "")) {
        ok <- ctx$add_step(list(op = "label", var = v, label = nl))
      }
      nn <- trimws(input$new_name %||% "")
      if (ok && nzchar(nn) && nn != v) {
        if (ctx$add_step(list(op = "rename", var = v, to = nn))) sel(nn)
      }
    })

    # Etiquetas de las categorías -----------------------------------------------------
    observeEvent(input$save_cats, {
      v <- sel(); d <- data()
      req(v, v %in% names(d), is.factor(d[[v]]))
      lv <- levels(d[[v]])
      nuevos <- vapply(seq_along(lv), function(i) trimws(input[[paste0("cat_", i)]] %||% lv[i] %||% ""), "")
      if (any(!nzchar(nuevos))) return(showNotification(t_("Ninguna categoría puede quedar sin etiqueta."), type = "error"))
      if (anyNA(lv)) return(showNotification(t_("Esta variable tiene una categoría «NA»: márcala antes como perdido en la pestaña Perdidos."), type = "error"))
      cambia <- nuevos != lv
      if (!any(cambia)) return(showNotification(t_("No has cambiado ninguna etiqueta."), type = "message"))
      ctx$add_step(list(op = "catlabels", var = v, map = as.list(stats::setNames(nuevos[cambia], lv[cambia]))))
    })

    # Variables sin etiqueta: aviso y propuesta ---------------------------------------
    output$label_notice <- renderUI({
      faltan <- unlabelled_vars(data())
      if (!length(faltan)) return(NULL)
      div(class = "c-label-notice",
        span(HTML(paste0("<strong>", length(faltan), "</strong>",
             if (length(faltan) == 1) t_(" variable no tiene etiqueta") else t_(" variables no tienen etiqueta"),
             t_(": se muestran con un nombre legible propuesto (<em>"), htmltools::htmlEscape(humanize_name(faltan[1])), "</em>",
             if (length(faltan) > 1) ", …", ")."))),
        if (ctx$can_edit()) actionLink(ns("labels_open"), t_("Revisar y poner etiquetas")))
    })

    observeEvent(input$labels_open, {
      faltan <- unlabelled_vars(data())
      req(length(faltan))
      lista <- utils::head(faltan, 150)
      showModal(modalDialog(title = t_("Poner etiquetas a las variables"), size = "l", easyClose = TRUE,
        p(class = "c-hint", t_("Te proponemos una etiqueta a partir del nombre de cada variable. Corrígela si hace falta; "),
          t_("deja vacía la casilla de las que no quieras etiquetar. Las etiquetas aparecen en tablas, gráficos y redes.")),
        if (length(faltan) > length(lista)) p(class = "c-hint", t_("Se muestran las %s primeras de %s.", length(lista), length(faltan))),
        div(class = "c-label-grid",
          lapply(seq_along(lista), function(i) div(class = "c-label-row",
            tags$code(lista[i]),
            textInput(ns(paste0("lab_", i)), NULL, value = humanize_name(lista[i]), width = "100%")))),
        footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("labels_ok"), t_("Guardar etiquetas"), class = "btn-primary"))))
    })
    observeEvent(input$labels_ok, {
      lista <- utils::head(unlabelled_vars(data()), 150)
      labs <- vapply(seq_along(lista), function(i) trimws(input[[paste0("lab_", i)]] %||% ""), "")
      keep <- nzchar(labs)
      removeModal()
      if (!any(keep)) return()
      ctx$add_step(list(op = "labels", labels = as.list(stats::setNames(labs[keep], lista[keep]))))
    })

    observeEvent(input$drop_var, {
      showModal(modalDialog(title = t_("Eliminar variable"), easyClose = TRUE,
        p(t_("La variable «%s» dejará de estar disponible en los análisis. Puedes recuperarla quitando este paso del historial.", sel())),
        footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("drop_ok"), t_("Eliminar"), class = "btn-danger-c"))))
    })
    observeEvent(input$drop_ok, {
      removeModal()
      if (ctx$add_step(list(op = "drop", vars = sel()))) sel(NULL)
    })

    observeEvent(input$do_recode, {
      v <- sel(); d <- data()
      to <- trimws(input$recode_name %||% "")
      if (is.numeric(d[[v]])) {
        br <- parse_numbers(input$cuts)
        if (!length(br)) return(showNotification(t_("Escribe los puntos de corte separados por comas."), type = "error"))
        if (ctx$add_step(list(op = "cut", var = v, to = to, breaks = br,
                              label = paste(var_label(d, v), t_("(tramos)"))))) sel(to)
      } else {
        groups <- recode_grupos()                  # los grupos que hay en pantalla
        if (!length(groups)) return(showNotification(t_("Arrastra al menos una categoría a un grupo."), type = "error"))
        if (anyDuplicated(vapply(groups, `[[`, "", "name"))) return(showNotification(t_("Los grupos deben tener nombres distintos."), type = "error"))
        if (ctx$add_step(list(op = "recode", var = v, to = to, groups = groups,
                              others = input$others %||% "na", label = var_label(d, v)))) sel(to)
      }
    })

    observeEvent(input$do_missing, {
      v <- sel(); x <- data()[[v]]
      vals <- if (is.factor(x)) input$missing_levels else parse_numbers(input$missing_values)
      if (!length(vals)) return(showNotification(t_("Elige al menos un valor."), type = "error"))
      if (is.numeric(x)) {
        # solo los que aparecen: un paso con valores que no están no cambia nada
        hay <- vals[vals %in% x]
        faltan <- setdiff(vals, hay)
        if (!length(hay)) return(showNotification(paste0(t_("Ninguno de esos valores ("), paste(vals, collapse = ", "),
                                                         t_(") aparece en "), v, t_(": no hay nada que marcar.")), type = "error", duration = 8))
        if (ctx$add_step(list(op = "missing", var = v, values = hay))) {
          n <- sum(x %in% hay)
          showNotification(paste0(fmt_int(n), if (n == 1) t_(" caso marcado") else t_(" casos marcados"), t_(" como perdido ("),
                                  paste(hay, collapse = ", "), ").",
                                  if (length(faltan)) paste0(t_(" No aparecen en la variable: "), paste(faltan, collapse = ", "), ".")),
                           type = "message", duration = 8)
        }
        return()
      }
      ctx$add_step(list(op = "missing", var = v, values = vals))
    })

    # Los perdidos de una variable categórica pasan a ser una categoría con nombre (NS/NC…)
    observeEvent(input$do_na_label, {
      v <- sel(); x <- data()[[v]]
      nombre <- trimws(input$na_name %||% "")
      if (!is.factor(x)) return(showNotification(t_("Cambia primero el tipo de la variable a categórica."), type = "error"))
      if (!nzchar(nombre)) return(showNotification(t_("Escribe el nombre de la categoría."), type = "error"))
      n <- sum(is.na(x))
      if (!n) return(showNotification(t_("Esta variable no tiene casos perdidos."), type = "error"))
      if (ctx$add_step(list(op = "na_label", var = v, label = nombre)))
        showNotification(paste0(fmt_int(n), if (n == 1) t_(" caso perdido pasa") else t_(" casos perdidos pasan"), t_(" a la categoría «"), nombre, "»."),
                         type = "message", duration = 8)
    })

    # Recuperar como válidos valores marcados antes como perdidos: se quitan del paso del historial
    observeEvent(input$do_restore, {
      if (!ctx$can_edit()) return(showNotification(t_("Este proyecto es de solo lectura."), type = "error"))
      v <- sel(); x <- data()[[v]]
      vals <- input$restore_values
      if (!length(vals)) return(showNotification(t_("Marca al menos un valor para recuperar."), type = "error"))
      nr <- missing_restore(proj$recipe, v, vals, is.factor(x))
      test <- tryCatch(apply_recipe(proj$original, nr, proj$dir), error = function(e) e)
      if (inherits(test, "error")) {
        return(showNotification(paste(t_("No se pueden recuperar esos valores porque otros cambios del historial dependen de que sigan como perdidos:"),
                                      error_es(test)), type = "error", duration = 10))
      }
      if (ctx$set_recipe(nr)) showNotification(paste0(t_("Recuperados como valores válidos: "), paste(vals, collapse = ", "), "."),
                                               type = "message", duration = 8)
    })

    observeEvent(input$do_type, {
      v <- sel(); x <- data()[[v]]
      if (identical(input$new_type, var_type(x))) return()
      ctx$add_step(list(op = "type", var = v, type = input$new_type))
    })

    observeEvent(input$do_levels, {
      v <- sel(); x <- data()[[v]]
      lv <- unlist(input$level_order)
      if (!length(lv) || identical(lv, levels(x))) return()
      ctx$add_step(list(op = "levels", var = v, levels = lv))
    })

    # Nueva variable ---------------------------------------------------------------------
    observeEvent(input$new_var, {
      if (!ctx$can_edit()) return(showNotification(t_("Este proyecto es de solo lectura."), type = "error"))
      showModal(modalDialog(title = t_("Nueva variable"), size = "l", easyClose = TRUE,
        div(class = "row",
          div(class = "col-md-6", textInput(ns("nv_name"), t_("Nombre"), placeholder = "edad_decadas")),
          div(class = "col-md-6", textInput(ns("nv_label"), t_("Etiqueta (opcional)")))),
        textAreaInput(ns("nv_expr"), t_("Fórmula"), rows = 2, placeholder = "round(edad / 10)"),
        div(class = "d-flex gap-2 align-items-center mb-2",
          selectizeInput(ns("nv_insert"), NULL, choices = stats::setNames(c("", names(data())), c(t_("Insertar variable…"), names(data()))), width = "260px"),
          span(class = "c-hint", "o escribe su nombre directamente")),
        uiOutput(ns("nv_preview")),
        formula_help(),
        footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("nv_create"), t_("Crear variable"), class = "btn-primary"))))
    })

    observeEvent(input$nv_insert, {
      req(nzchar(input$nv_insert))
      updateTextAreaInput(session, "nv_expr", value = paste0(input$nv_expr %||% "", input$nv_insert))
      updateSelectizeInput(session, "nv_insert", selected = "")
    })

    output$nv_preview <- renderUI({
      e <- trimws(input$nv_expr %||% "")
      if (!nzchar(e)) return(NULL)
      r <- tryCatch(eval_safe(e, data()), error = function(err) err)
      if (inherits(r, "error")) return(div(class = "c-msg-error", error_es(r)))
      if (length(r) != nrow(data()) && length(r) != 1) return(div(class = "c-msg-error", t_("La fórmula no da un valor por caso.")))
      # en una categórica (p. ej., ntiles) interesa cuántos casos caen en cada categoría
      if (is.factor(r) && nlevels(r) <= 20) {
        tb <- table(r)
        return(div(class = "c-stats mb-2", t_("Casos: "), paste0(names(tb), ": ", fmt_int(as.integer(tb)), collapse = " · ")))
      }
      ej <- utils::head(r, 6)
      div(class = "c-stats mb-2", t_("Primeros valores: "), paste(format(ej, digits = 3), collapse = " · "),
          if (is.numeric(r)) paste0(t_(" · media "), fmt_num(mean(r, na.rm = TRUE))))
    })

    observeEvent(input$nv_create, {
      nm <- trimws(input$nv_name %||% "")
      ok <- ctx$add_step(list(op = "compute", to = nm, expr = trimws(input$nv_expr %||% ""),
                              label = trimws(input$nv_label %||% "")))
      if (ok) { removeModal(); sel(nm) }
    })

    # Conjuntos de respuesta múltiple ----------------------------------------------------
    output$mrsets_ui <- renderUI({
      d <- data()
      sets <- mrsets(d)
      sug <- mr_suggest(d)
      tipo <- function(t) t_(switch(t, dicotomias = "dicotomías", categorias = "categorías", "texto"))
      tagList(
        tags$h2(t_("Respuesta múltiple")),
        if (!length(sets)) p(class = "c-hint", t_("Agrupa en un conjunto las variables de una pregunta de respuesta múltiple "),
                             t_("para analizarlas juntas en Tablas y en Análisis.")),
        if (length(sets)) tags$ul(class = "list-unstyled mb-2", lapply(sets, function(s) tags$li(
          class = "d-flex justify-content-between align-items-start mb-2",
          div(tags$strong(mr_label(s)), if (mr_is_hidden(s)) tagList(" ", span(class = "c-chip warn", t_("oculto"))),
              span(class = "small-2", paste0(" · ", tipo(s$type), " · ", length(s$vars),
                                             if (length(s$vars) == 1) t_(" variable") else t_(" variables"),
                                             if (s$type == "dicotomias") paste0(" · ", mr_cuenta_txt(s$value)))),
              div(class = "small-2", paste(s$vars, collapse = ", ")),
              if (length(s$merge)) div(class = "small-2 c-mr-merged", t_("Opciones juntadas: "),
                paste(vapply(s$merge, function(g) paste0("«", g$name, "» = ", paste(g$from, collapse = " + ")), ""), collapse = "; ")),
              if (length(s$relabel) || length(s$order)) div(class = "small-2 c-mr-merged", t_("Editado: "),
                paste(c(if (length(s$relabel)) paste0(length(s$relabel), if (length(s$relabel) == 1) t_(" opción renombrada") else t_(" opciones renombradas")),
                        if (length(s$order)) t_("orden propio")), collapse = " · ")),
              if (length(mr_opciones_txt(s))) div(class = "small-2 c-mr-merged", paste(mr_opciones_txt(s), collapse = " · "))),
          if (ctx$can_edit()) div(class = "c-vg-acts small-2",
            tags$a(href = "#", onclick = sprintf("caringAction('%s', %s, 'edit', event)", ns("mr_action"), js_str(s$name)),
                   `aria-label` = paste(t_("Editar las etiquetas y el orden de"), mr_label(s)), t_("editar")),
            tags$a(href = "#", onclick = sprintf("caringAction('%s', %s, 'merge', event)", ns("mr_action"), js_str(s$name)),
                   `aria-label` = paste(t_("Juntar opciones de"), mr_label(s)), t_("juntar opciones")),
            tags$a(href = "#", onclick = sprintf("caringAction('%s', %s, 'hide', event)", ns("mr_action"), js_str(s$name)),
                   `aria-label` = paste(if (mr_is_hidden(s)) t_("Mostrar") else t_("Ocultar"), t_("el conjunto"), mr_label(s), t_("en los análisis")),
                   if (mr_is_hidden(s)) "mostrar" else "ocultar"),
            tags$a(href = "#", onclick = sprintf("caringAction('%s', %s, 'drop', event)", ns("mr_action"), js_str(s$name)),
                   `aria-label` = paste(t_("Quitar el conjunto"), mr_label(s)), t_("quitar")))))),
        # Desplegable cerrado por defecto: solo se abre si la persona lo pulsa.
        if (length(sug) && ctx$can_edit()) tags$details(class = "c-mr-sug mt-2",
          tags$summary(tags$strong(t_("Sugerencias")), paste0(" (", length(sug), ")"),
                       span(class = "small-2", t_(" · variables con el mismo prefijo y las mismas categorías"))),
          tags$ul(class = "list-unstyled mb-0 mt-2", lapply(seq_along(sug), function(i) {
            g <- sug[[i]]
            tags$li(class = "d-flex justify-content-between align-items-center gap-2 mt-1",
              span(tags$code(g$name), paste0(" · ", length(g$vars), t_(" variables ("), tipo(g$type),
                                             if (!is.null(g$value)) paste0(", ", mr_cuenta_txt(g$value)), ")")),
              tags$a(href = "#", onclick = sprintf("caringAction('%s', '%d', 'suggest', event)", ns("mr_action"), i), t_("crear")))
          })))
      )
    })

    mr_propuesta <- proponer_al_elegir(input, session, "mr_vars", "mr_name", "mr_label", function(vs) {
      d <- data(); propuesta_nombre_etiqueta(d, vs, usados = c(names(d), names(mrsets(d))))
    })
    mr_modal <- function(pre = list()) {
      d <- data()
      p0 <- mr_propuesta(pre$vars)                 # lo que traiga la sugerencia manda; si no, la propuesta
      if (!nzchar(pre$name %||% "")) pre$name <- p0$name
      if (!nzchar(pre$label %||% "")) pre$label <- p0$label
      showModal(modalDialog(title = t_("Conjunto de respuesta múltiple"), size = "l", easyClose = TRUE,
        p(class = "c-hint", t_("Agrupa las variables de una pregunta en la que se puede marcar más de una opción. "),
          t_("No se modifica ninguna variable: el conjunto queda en el historial y se puede quitar.")),
        div(class = "row",
          div(class = "col-md-6", textInput(ns("mr_name"), t_("Nombre (sin espacios)"), value = pre$name %||% "", placeholder = "aficiones")),
          div(class = "col-md-6", textInput(ns("mr_label"), t_("Etiqueta (opcional)"), value = pre$label %||% "", placeholder = t_("Aficiones en el tiempo libre")))),
        radioButtons(ns("mr_type"), t_("¿Cómo están codificadas las respuestas?"), t_n(mr_types), selected = pre$type %||% "dicotomias"),
        uiOutput(ns("mr_type_help")),
        # las que vienen puestas se ofrecen aunque estén ocultas
        selectizeInput(ns("mr_vars"), t_("Variables"), choices = elegidas_primero(union(shown_vars(d), pre$vars), pre$vars), selected = pre$vars,
                       multiple = TRUE, options = opciones_ordenadas(t_("Elige las variables…"))),
        uiOutput(ns("mr_extra")),
        conditionalPanel("input.mr_type == 'dicotomias'", ns = ns, mr_casillas(ns, "mr"), uiOutput(ns("mr_opc_valores"))),
        uiOutput(ns("mr_preview")),
        footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("mr_create"), t_("Crear conjunto"), class = "btn-primary"))))
      session$userData$mr_pre_value <- pre$value
      session$userData$mr_valor <- NULL
    }

    # con variables marcadas en la lista, la ventana las trae ya puestas, en el orden de los datos
    observeEvent(input$new_mr, {
      if (!ctx$can_edit()) return(showNotification(t_("Este proyecto es de solo lectura."), type = "error"))
      marcadas <- intersect(names(data()), vars_ctx$selected())
      mr_modal(list(vars = if (length(marcadas)) marcadas))
    })

    observeEvent(input$mr_action, {
      a <- input$mr_action
      if (a$action == "drop") {
        ctx$add_step(list(op = "mrset_drop", name = a$id))
      } else if (a$action == "suggest") {
        g <- mr_suggest(data())[[as.integer(a$id)]]
        req(g)
        mr_modal(g)
      } else if (a$action == "merge") {
        if (!ctx$can_edit()) return(showNotification(t_("Este proyecto es de solo lectura."), type = "error"))
        merge_modal(a$id)
      } else if (a$action == "edit") {
        if (!ctx$can_edit()) return(showNotification(t_("Este proyecto es de solo lectura."), type = "error"))
        edit_modal(a$id)
      } else if (a$action == "hide") {
        toggle_mr_hidden(a$id)
      }
    })

    # Ocultar o mostrar un conjunto en los análisis: sigue en los datos, pero no se ofrece en Explorar ni en Redes.
    # Si el último paso ya era ocultar este mismo conjunto, se actualiza en su sitio (ctx$upsert_step).
    toggle_mr_hidden <- function(name) {
      if (!ctx$can_edit()) return(showNotification(t_("Este proyecto es de solo lectura."), type = "error"))
      set <- mrsets(data())[[name]]
      req(set)
      oculto <- !mr_is_hidden(set)
      ok <- ctx$upsert_step(list(op = "mrset_hide", name = name, hidden = oculto),
                            same = function(prev) identical(prev$op, "mrset_hide") && identical(prev$name, name))
      if (ok) showNotification(if (oculto) t_("Conjunto oculto: sigue en los datos, pero no se ofrece en los análisis.")
                               else t_("El conjunto vuelve a ofrecerse en los análisis."), type = "message")
      ok
    }

    # Pulsar un conjunto («m.nombre») en la lista de variables abre su edición
    observeEvent(input$pick, {
      p <- input$pick
      if (!startsWith(p, "mr:")) return()
      if (!ctx$can_edit()) return(showNotification(t_("Este proyecto es de solo lectura."), type = "error"))
      if (!is.null(mrsets(data())[[sub("^mr:", "", p)]])) edit_modal(sub("^mr:", "", p))
    })

    # Editar etiquetas y orden de un conjunto ---------------------------------------------
    # La etiqueta general (la pregunta), el nombre de cada opción y el orden en que salen en las
    # tablas y los gráficos. Queda en el historial; las variables no se tocan. Se aplica después de
    # juntar opciones, así que se editan las opciones tal como han quedado.
    ed <- reactiveValues(name = NULL, gen = 0, keys = NULL, order = NULL, names = NULL, n = NULL, extras = NULL, visto = 0)
    ed_pref <- function() paste0("ed", ed$gen)                       # casillas y valores nuevos en cada ventana
    ed_id <- function(i) paste0("ed_name_", ed$gen, "_", i)          # un campo por opción, nuevo en cada ventana

    edit_modal <- function(name) {
      d <- data(); set <- mrsets(d)[[name]]
      req(set)
      keys <- mr_edit_options(d, set)
      rl <- unlist(set$relabel)
      nom <- vapply(keys, function(k) if (k %in% names(rl) && nzchar(rl[[k]])) rl[[k]] else k, "")
      orden_actual <- names(mr_incidences(d, set))                  # cómo están ahora, con nombres nuevos
      pos <- match(orden_actual, nom); pos <- pos[!is.na(pos)]
      ed$name <- name; ed$gen <- ed$gen + 1; ed$keys <- keys
      ed$order <- keys[c(pos, setdiff(seq_along(keys), pos))]
      ed$names <- stats::setNames(as.list(nom), keys)
      sin_editar <- mr_incidences(d, utils::modifyList(set, list(relabel = NULL, order = NULL)))
      ed$n <- colSums(sin_editar, na.rm = TRUE)
      ed$extras <- attr(sin_editar, "extras")
      showModal(modalDialog(title = t_("Editar el conjunto «%s»", mr_label(set)), size = "l", easyClose = TRUE,
        p(class = "c-hint", t_("Cambia la etiqueta del conjunto y el nombre de cada opción, y pon las opciones en el orden en que quieras "),
          t_("verlas en las tablas y los gráficos. No se cambia ninguna variable: queda en el historial y se puede quitar.")),
        textInput(ns("ed_label"), t_("Etiqueta del conjunto (la pregunta)"), value = set$label %||% "", width = "100%",
                  placeholder = set$name),
        if (set$type == "dicotomias") {
          vals <- mr_valores(d, set$vars)
          actual <- intersect(set$value, vals)
          if (!length(actual)) actual <- vals[vals %in% set$values]
          mr_valor_ui(ns(paste0(ed_pref(), "_valor")), vals, actual)
        },
        tags$strong(t_("Opciones")),
        div(class = "d-flex gap-2 flex-wrap mb-2 mt-1",
          actionButton(ns("ed_freq"), t_("Ordenar por frecuencia"), class = "btn-light-c btn-sm"),
          actionButton(ns("ed_az"), t_("Ordenar de la A a la Z"), class = "btn-light-c btn-sm"),
          actionButton(ns("ed_orig"), t_("Orden de las variables"), class = "btn-light-c btn-sm"),
          actionButton(ns("ed_reset"), t_("Quitar los nombres nuevos"), class = "btn-light-c btn-sm")),
        uiOutput(ns("ed_body")),
        if (set$type == "dicotomias") div(class = "mt-3",
          tags$strong(t_("Casos que no marcan nada, y porcentajes")),
          mr_casillas(ns, ed_pref(), set), uiOutput(ns("ed_opc_valores")), uiOutput(ns("ed_opc_info"))),
        footer = tagList(
          # a la izquierda: ocultar o mostrar el conjunto en los análisis (no guarda lo demás)
          actionButton(ns("ed_hide"), if (mr_is_hidden(set)) t_("Mostrar el conjunto") else t_("Ocultar el conjunto"),
                       class = "btn-light-c me-auto"),
          modalButton(t_("Cancelar")), actionButton(ns("ed_save"), t_("Guardar"), class = "btn-primary"))))
    }

    ed_marcadas <- function() mr_lista_valores(input[[paste0(ed_pref(), "_valor")]])
    ed_valor <- function(set) { v <- ed_marcadas(); if (length(v)) v else set$value }
    # para distinguir «se han desmarcado todas» de una ventana en la que no había ninguna
    observe(if (length(ed_marcadas())) isolate(ed$visto <- ed$gen))
    # al cambiar de categoría, los recuentos de cada opción son otros
    observe({
      req(ed$name)
      d <- data(); set <- mrsets(d)[[isolate(ed$name)]]
      req(set, set$type == "dicotomias")
      v <- mr_lista_valores(input[[paste0(isolate(ed_pref()), "_valor")]])
      req(length(v))
      set$value <- v; set$values <- mr_equivalent_values(d, set$vars, v)
      set[c("relabel", "order")] <- NULL                               # los recuentos van por el nombre original
      n <- colSums(mr_incidences(d, set), na.rm = TRUE)
      isolate(if (!identical(as.numeric(n[ed$keys]), as.numeric(ed$n[ed$keys]))) { ed_collect(); ed$n <- n })
    })

    output$ed_opc_valores <- renderUI({
      req(ed$name)
      d <- data(); set <- mrsets(d)[[ed$name]]
      req(set, set$type == "dicotomias")
      # sin opciones guardadas todavía, se proponen los valores por su nombre
      guardado <- if (any(mr_opciones_campos %in% names(set))) list(nsnc = set$nsnc %||% character(), np = set$np %||% character()) else list()
      mr_valores_ui(ns, ed_pref(), d, set$vars, ed_valor(set), guardado)
    })
    output$ed_opc_info <- renderUI({
      req(ed$name)
      d <- data(); set <- mrsets(d)[[ed$name]]
      req(set, set$type == "dicotomias")
      o <- mr_leer_opciones(input, ed_pref())
      if (!length(o)) return(NULL)
      x <- tryCatch(mr_set_opciones(d, c(list(name = ed$name, value = ed_valor(set)), o)), error = function(e) e)
      if (inherits(x, "error")) return(div(class = "c-msg-error", error_es(x)))
      mr_reparto_ui(x, mrsets(x)[[ed$name]])
    })

    observeEvent(input$ed_hide, {
      req(ed$name)
      if (isTRUE(toggle_mr_hidden(ed$name))) removeModal()
    })

    # Lo que hay escrito en los campos, antes de cambiar nada de sitio
    ed_collect <- function() {
      for (i in seq_along(ed$keys)) {
        v <- input[[ed_id(i)]]
        if (!is.null(v)) ed$names[[ed$keys[i]]] <- v
      }
    }
    ed_nombres <- function() {
      nm <- trimws(vapply(ed$keys, function(k) as.character(ed$names[[k]] %||% k), ""))
      ifelse(nzchar(nm), nm, ed$keys)
    }

    output$ed_body <- renderUI({
      req(ed$name)
      keys <- ed$keys; ord <- ed$order; nms <- isolate(ed$names); n <- ed$n
      div(style = "max-height:380px; overflow:auto; padding-right:6px",
        lapply(seq_along(ord), function(p) {
          k <- ord[p]; i <- match(k, keys)
          div(class = "d-flex align-items-center gap-2 mb-1",
            span(class = "small-2", style = "width:1.8em; text-align:right", p),
            div(style = "flex:1",
                textInput(ns(ed_id(i)), span(class = "visually-hidden", paste(t_("Nombre de la opción"), k)),
                          value = nms[[k]] %||% k, width = "100%")),
            span(class = "small-2", style = "min-width:5.5em", paste0("n = ", fmt_int(n[[k]] %||% 0))),
            tags$a(href = "#", style = "text-decoration:none", `aria-label` = paste(t_("Subir"), k),
                   onclick = sprintf("caringAction('%s', %d, 'up', event)", ns("ed_move"), p), "↑"),
            tags$a(href = "#", style = "text-decoration:none", `aria-label` = paste(t_("Bajar"), k),
                   onclick = sprintf("caringAction('%s', %d, 'down', event)", ns("ed_move"), p), "↓"))
        }))
    })

    observeEvent(input$ed_move, {
      req(ed$name)
      a <- input$ed_move; p <- suppressWarnings(as.integer(a$id))
      o <- ed$order; q <- if (identical(a$action, "up")) p - 1L else p + 1L
      if (is.na(p) || p < 1 || p > length(o) || q < 1 || q > length(o)) return()
      ed_collect()
      o[c(p, q)] <- o[c(q, p)]
      ed$order <- o
    })
    observeEvent(input$ed_freq, {
      req(ed$name); ed_collect()
      # NS/NC, Otros y similares van al final, como al ordenar por frecuencia en Explorar
      ed$order <- ed$keys[orden_pos(as.numeric(ed$n[ed$keys]), "desc", ifelse(ed$keys %in% ed$extras, "Otros", ed_nombres()), TRUE)]
    })
    observeEvent(input$ed_az, {
      req(ed$name); ed_collect()
      ed$order <- ed$keys[order(tolower(ed_nombres()), seq_along(ed$keys))]
    })
    observeEvent(input$ed_orig, { req(ed$name); ed_collect(); ed$order <- ed$keys })
    observeEvent(input$ed_reset, {
      req(ed$name)
      ed$names <- stats::setNames(as.list(ed$keys), ed$keys)
      ed$gen <- ed$gen + 1                                            # campos nuevos con los nombres de siempre
    })

    observeEvent(input$ed_save, {
      req(ed$name)
      ed_collect()
      keys <- ed$keys; nm <- ed_nombres()
      cambia <- nm != keys
      s <- list(op = "mrset_edit", name = ed$name, label = trimws(input$ed_label %||% ""),
                relabel = as.list(stats::setNames(nm[cambia], keys[cambia])),
                order = as.list(nm[match(ed$order, keys)]))
      d <- data(); set <- mrsets(d)[[ed$name]]
      if (set$type == "dicotomias" && identical(ed$visto, ed$gen) && !length(ed_marcadas())) {
        return(showNotification(t_("Elige al menos una categoría que cuente como «marcado»."), type = "error", duration = 8))
      }
      x <- tryCatch(mr_set_edit(d, s), error = function(e) e)
      if (inherits(x, "error")) return(showNotification(error_es(x), type = "error", duration = 8))
      # la categoría que cuenta, «Ninguno», «NS/NC» y la base por pregunta van en un paso aparte
      paso_opc <- NULL
      if (set$type == "dicotomias") {
        o <- c(list(name = ed$name, value = ed_valor(set)), mr_leer_opciones(input, ed_pref()))
        nuevo <- tryCatch(mr_set_opciones(d, o), error = function(e) e)
        if (inherits(nuevo, "error")) return(showNotification(error_es(nuevo), type = "error", duration = 8))
        ahora <- mrsets(nuevo)[[ed$name]]
        if (!setequal(ahora$values, set$values) || !identical(ahora[mr_opciones_campos], set[mr_opciones_campos])) {
          # el paso lleva siempre la categoría: si sustituye a uno anterior, no se vuelve a la de antes
          paso_opc <- c(list(op = "mrset_opciones", name = ed$name, value = ahora$value),
                        ahora[intersect(mr_opciones_campos, names(ahora))])
        }
      }
      hay_edicion <- !identical(mrsets(x)[[ed$name]], set)
      if (!hay_edicion && is.null(paso_opc)) {
        removeModal(); return(showNotification(t_("No has cambiado nada."), type = "message"))
      }
      if (!is.null(paso_opc) &&
          !ctx$upsert_step(paso_opc, same = function(prev) identical(prev$op, "mrset_opciones") && identical(prev$name, paso_opc$name))) {
        return()
      }
      if (hay_edicion) {
        e <- mr_edit_check(d, set, s)                                  # la versión normalizada es la que se guarda
        s$relabel <- e$relabel; s$order <- e$order
        if (!ctx$upsert_step(s, same = function(prev) identical(prev$op, "mrset_edit") && identical(prev$name, s$name))) return()
      }
      removeModal()
      showNotification(t_("Conjunto editado. Se usa así en Tablas y en Análisis."), type = "message")
    })

    # Juntar opciones de un conjunto ------------------------------------------------------
    # Se arrastran las opciones a grupos; cada grupo pasa a ser una sola opción con el
    # nombre que se le ponga (igual que una de ellas o nuevo). Queda en el historial.
    mm <- reactiveValues(name = NULL, init = NULL, k = 1, gen = 0)
    mm_id <- function(what, i) paste0("mm_", what, "_", mm$gen, "_", i)   # cada ventana con sus propios campos
    merge_modal <- function(name) {
      set <- mrsets(data())[[name]]
      req(set)
      mm$name <- name
      mm$gen <- mm$gen + 1
      mm$init <- set$merge %||% list()
      mm$k <- max(1, length(mm$init))
      showModal(modalDialog(title = t_("Juntar opciones de «%s»", mr_label(set)), size = "l", easyClose = TRUE,
        p(class = "c-hint", t_("Arrastra a un mismo grupo las opciones que quieras contar como una sola y ponle nombre: "),
          t_("puede ser el de una de ellas o uno nuevo. Un caso cuenta en la nueva opción si marcó cualquiera de las que juntas. "),
          t_("Si dejas el nombre vacío, se llama como la primera. No se cambia ninguna variable.")),
        uiOutput(ns("mm_body")),
        div(class = "d-flex gap-2 mb-3",
          actionButton(ns("mm_more"), t_("+ Otro grupo"), class = "btn-light-c btn-sm"),
          if (length(mm$init)) actionButton(ns("mm_clear"), t_("Deshacer todas las uniones"), class = "btn-light-c btn-sm")),
        uiOutput(ns("mm_preview")),
        footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("mm_save"), t_("Guardar"), class = "btn-primary"))))
    }

    # Estado actual de los grupos (lo que hay en pantalla o, la primera vez, lo guardado)
    mm_groups <- function() {
      lapply(seq_len(mm$k), function(i) {
        from <- input[[mm_id("grp", i)]]
        nm <- input[[mm_id("name", i)]]
        ini <- if (i <= length(mm$init)) mm$init[[i]]
        list(name = trimws(nm %||% ini$name %||% ""), from = if (is.null(from)) ini$from %||% character() else unlist(from))
      })
    }

    output$mm_body <- renderUI({
      req(mm$name)
      d <- data(); set <- mrsets(d)[[mm$name]]
      req(set)
      k <- mm$k
      grupos <- isolate(mm_groups())
      opts <- mr_raw_options(d, set)
      n <- colSums(mr_incidences(d, utils::modifyList(set, list(merge = NULL))), na.rm = TRUE)
      lab <- function(o) stats::setNames(lapply(o, function(x) paste0(x, " (", fmt_int(n[[x]]), ")")), o)
      en_grupo <- unlist(lapply(grupos, `[[`, "from"))
      div(class = "c-bucket",
        do.call(sortable::bucket_list, c(
          list(header = NULL, group_name = ns(paste0("mm_bucket_", mm$gen)), orientation = "vertical",
               sortable::add_rank_list(t_("Sin juntar"), labels = lab(setdiff(opts, en_grupo)), input_id = ns(mm_id("grp", 0)))),
          lapply(seq_len(k), function(i) sortable::add_rank_list(
            paste(t_("Grupo"), i), labels = lab(intersect(grupos[[i]]$from, opts)), input_id = ns(mm_id("grp", i)))))),
        div(class = "row g-2",
          lapply(seq_len(k), function(i) div(class = "col-6 col-md-4",
            textInput(ns(mm_id("name", i)), paste(t_("Nombre del grupo"), i), value = grupos[[i]]$name,
                      placeholder = t_("como la primera"))))))
    })

    observeEvent(input$mm_more, { mm$init <- mm_groups(); mm$k <- min(mm$k + 1, 12) })
    observeEvent(input$mm_clear, {
      req(mm$name)
      if (ctx$upsert_step(list(op = "mrset_merge", name = mm$name, merge = list()),
                          same = function(prev) identical(prev$op, "mrset_merge") && identical(prev$name, mm$name))) {
        removeModal(); showNotification(t_("Se han deshecho las uniones del conjunto."), type = "message")
      }
    })

    mm_draft <- reactive({
      g <- Filter(function(x) length(x$from), mm_groups())
      list(op = "mrset_merge", name = mm$name, merge = g)
    })

    output$mm_preview <- renderUI({
      req(mm$name)
      s <- mm_draft()
      if (!length(s$merge)) return(p(class = "c-hint", t_("Arrastra al menos una opción a un grupo.")))
      x <- tryCatch(mr_set_merge(data(), s), error = function(e) e)
      if (inherits(x, "error")) return(div(class = "c-msg-error", error_es(x)))
      f <- mr_freq(x, mrsets(x)[[mm$name]])
      nuevas <- vapply(mrsets(x)[[mm$name]]$merge, `[[`, "", "name")
      tab <- data.frame(Opción = ifelse(f$opcion %in% nuevas, paste0(f$opcion, " ●"), f$opcion),
                        n = fmt_int(round(f$n)), `% de casos` = fmt_pct(f$pct_casos), check.names = FALSE)
      div(tags$strong(t_("Vista previa")), span(class = "small-2", t_(" · ● opción juntada")),
          div(style = "max-height:260px; overflow:auto", html_table(tab)))
    })

    observeEvent(input$mm_save, {
      req(mm$name)
      s <- mm_draft()
      x <- tryCatch(mr_set_merge(data(), s), error = function(e) e)
      if (inherits(x, "error")) return(showNotification(error_es(x), type = "error", duration = 8))
      s$merge <- mrsets(x)[[mm$name]]$merge %||% list()          # con los nombres ya completados
      if (ctx$upsert_step(s, same = function(prev) identical(prev$op, "mrset_merge") && identical(prev$name, mm$name))) {
        removeModal()
        showNotification(t_("Opciones juntadas. Se usan así en Tablas y en Análisis."), type = "message")
      }
    })

    output$mr_type_help <- renderUI({
      p(class = "c-hint", style = "margin-top:-8px", switch(input$mr_type %||% "dicotomias",
        dicotomias = t_("Ejemplo: p5_deporte, p5_cine, p5_viajes… cada una con Sí/No o 1/0. Cada variable es una opción."),
        categorias = t_("Ejemplo: p5_1 (primera mención), p5_2 (segunda)… cada una con el código de la opción elegida."),
        texto = t_("Ejemplo: una variable con «deporte;cine;viajes». Elige una sola variable y el separador.")))
    })

    observeEvent(input$mr_type, {
      d <- data()
      ch <- if (identical(input$mr_type, "texto")) names(d)[vapply(d, function(x) is.character(x) || is.factor(x), logical(1))]
            else names(d)[vapply(d, function(x) is.factor(x) || is.numeric(x), logical(1))]
      updateSelectizeInput(session, "mr_vars", choices = ch, selected = intersect(isolate(input$mr_vars), ch))
    }, ignoreInit = TRUE)

    output$mr_extra <- renderUI({
      t <- input$mr_type %||% "dicotomias"
      d <- data()
      if (t == "dicotomias") {
        vs <- intersect(input$mr_vars, names(d))
        vals <- mr_valores(d, vs)
        if (!length(vals)) return(NULL)
        # lo ya elegido en esta ventana manda (esto se vuelve a dibujar al cambiar las variables); si no, lo propuesto
        elegido <- intersect(session$userData$mr_valor, vals)
        if (!length(elegido)) elegido <- intersect(session$userData$mr_pre_value, vals)
        mr_valor_ui(ns("mr_value"), vals, if (length(elegido)) elegido else mr_valor_marcado(vals))
      } else if (t == "texto") {
        textInput(ns("mr_sep"), t_("Separador de las opciones"), value = ";")
      }
    })

    observeEvent(input$mr_value, session$userData$mr_valor <- mr_lista_valores(input$mr_value),
                 ignoreNULL = FALSE, ignoreInit = TRUE)

    output$mr_opc_valores <- renderUI({
      d <- data()
      vs <- intersect(input$mr_vars, names(d))
      req(length(vs), input$mr_value)
      mr_valores_ui(ns, "mr", d, vs, input$mr_value, isolate(list(nsnc = input$mr_nsnc, np = input$mr_np)))
    })

    mr_draft <- reactive({
      s <- list(op = "mrset", name = trimws(input$mr_name %||% ""), label = trimws(input$mr_label %||% ""),
                type = input$mr_type %||% "dicotomias", vars = input$mr_vars,
                value = input$mr_value, sep = input$mr_sep %||% ";")
      if (s$type == "dicotomias") s <- c(s, mr_leer_opciones(input, "mr"))
      s
    })

    output$mr_preview <- renderUI({
      s <- mr_draft()
      if (!length(s$vars)) return(NULL)
      if (s$type == "dicotomias" && length(s$vars) > 1 && !length(mr_lista_valores(s$value))) {
        return(p(class = "c-hint", t_("Elige las categorías que cuentan como «marcado» para ver la vista previa.")))
      }
      if (!nzchar(s$name)) s$name <- "vista_previa"
      x <- tryCatch(mr_add(data(), s), error = function(e) e)
      if (inherits(x, "error")) return(div(class = "c-msg-error", error_es(x)))
      set <- mrsets(x)[[s$name]]
      f <- mr_freq(x, set)
      vacias <- mr_empty_options(x, set)
      tab <- data.frame(Opción = f$opcion, n = fmt_int(round(f$n)), `% de casos` = fmt_pct(f$pct_casos), check.names = FALSE)
      if (identical(set$base, "opcion")) tab$Base <- fmt_int(round(f$base))
      tagList(
        if (length(vacias$opciones)) div(class = "alert alert-warning py-2",
          tags$strong(if (length(vacias$opciones) == 1) t_("Una opción no tiene ninguna respuesta marcada")
                      else t_("%s opciones no tienen ninguna respuesta marcada", length(vacias$opciones))),
          if (length(vacias$detalle)) tagList(": ", paste(vacias$detalle, collapse = "; "),
            t_(". Comprueba que el valor elegido es el que significa «marcado» en todas las variables."))),
        div(tags$strong(t_("Vista previa")), span(class = "small-2", paste0(" · ", fmt_int(round(attr(f, "casos"))), t_(" casos con respuesta"),
                                                                       if (set$type == "dicotomias") paste0(" · ", mr_cuenta_txt(set$value)))),
            div(style = "max-height:260px; overflow:auto", html_table(tab))),
        mr_reparto_ui(x, set))
    })

    observeEvent(input$mr_create, {
      if (ctx$add_step(mr_draft())) { removeModal(); showNotification(t_("Conjunto creado. Ya puedes usarlo en Tablas y en Análisis."), type = "message") }
    })

    # Historial -------------------------------------------------------------------------
    # Estudio del CIS: se puede añadir (o volver a añadir) el paso que armoniza las
    # sociodemográficas. Va siempre el primero, porque trabaja sobre el archivo original.
    cis_info <- reactive({
      req(proj$dir)
      tryCatch(es_cis(project_original(proj$dir), proj$info$archivo %||% ""), error = function(e) NULL)
    })
    cis_offer <- function() {
      cis <- cis_info()
      if (is.null(cis) || !ctx$can_edit() || any(vapply(proj$recipe, function(s) identical(s$op, "cis"), logical(1)))) return(NULL)
      div(class = "c-hint mb-2", t_("Este archivo es el estudio del CIS n.º "), cis$estudio, ". ",
          actionLink(ns("cis_add"), t_("Armonizar sus variables sociodemográficas")))
    }
    observeEvent(input$cis_add, {
      cis <- cis_info()
      req(cis)
      # Si los cambios ya hechos usan variables que la armonización sustituye, se avisa antes
      choque <- tryCatch(withProgress(message = t_("Comprobando el estudio del CIS…"), value = 0.5,
        cis_choques(proj$original, proj$recipe, project_original(proj$dir), cis$estudio)), error = function(e) character())
      if (length(choque)) {
        return(showModal(modalDialog(title = t_("Antes de armonizar"), easyClose = TRUE,
          p(t_("Algunos cambios del historial usan "), if (length(choque) == 1) t_("la variable ") else t_("las variables "),
            tags$strong(paste(choque, collapse = ", ")), t_(". Al armonizar, "),
            if (length(choque) == 1) t_("la del archivo pasa") else t_("las del archivo pasan"), t_(" a llamarse "),
            tags$code(paste0(choque[1], "_ORIG")), if (length(choque) > 1) "…", t_(" y esos cambios se harán sobre "),
            if (length(choque) == 1) t_("la armonizada") else t_("las armonizadas"), t_(", que se llaman igual.")),
          p(class = "c-hint", t_("Si no es lo que quieres, cancela, quita esos cambios del historial, armoniza y vuelve a hacerlos.")),
          footer = tagList(modalButton(t_("Cancelar")),
                           actionButton(ns("cis_add_ok"), t_("Armonizar igualmente"), class = "btn-primary")))))
      }
      cis_apply()
    })
    observeEvent(input$cis_add_ok, { removeModal(); cis_apply() })
    cis_apply <- function() {
      cis <- cis_info()
      req(cis)
      nr <- c(list(cis_step(cis, proj$info$archivo)), proj$recipe)
      test <- withProgress(message = t_("Armonizando las variables del CIS…"), value = 0.5,
                           tryCatch(apply_recipe(proj$original, nr, proj$dir), error = function(e) e))
      if (inherits(test, "error")) return(showNotification(error_es(test), type = "error", duration = 10))
      ctx$set_recipe(nr)
      showNotification(t_("Variables del CIS armonizadas. El paso aparece el primero en el historial."), type = "message")
    }

    output$history <- renderUI({
      r <- proj$recipe
      if (!length(r)) return(tagList(cis_offer(),
        p(class = "c-hint", t_("Todavía no has hecho cambios. Los datos originales nunca se modifican: cada cambio queda aquí y se puede quitar."))))
      tagList(
        cis_offer(),
        tags$ol(lapply(seq_along(r), function(i) tags$li(
          step_label(r[[i]]), " ",
          if (ctx$can_edit()) tags$a(href = "#", class = "undo small-2",
            onclick = sprintf("caringAction('%s', %d, 'remove', event)", ns("hist"), i), t_("quitar"))))),
        if (ctx$can_edit()) actionButton(ns("undo"), t_("Deshacer el último cambio"), class = "btn-light-c mt-2")
      )
    })

    observeEvent(input$undo, {
      r <- proj$recipe
      if (length(r)) ctx$set_recipe(r[-length(r)])
    })

    observeEvent(input$hist, {
      i <- as.integer(input$hist$id)
      r <- proj$recipe
      req(i >= 1, i <= length(r))
      nr <- r[-i]
      test <- tryCatch(apply_recipe(proj$original, nr, proj$dir), error = function(e) e)
      if (inherits(test, "error")) {
        return(showNotification(paste(t_("No se puede quitar este paso porque otros dependen de él:"), error_es(test)),
                                type = "error", duration = 10))
      }
      ctx$set_recipe(nr)
    })

    output$dl_script <- downloadHandler(
      filename = function() paste0(safe_filename(proj$info$nombre), "_preparacion.R"),
      content = function(file) writeLines(recipe_to_code(proj$recipe, proj$info$archivo), file, useBytes = TRUE)
    )

    # Tabla de casos -----------------------------------------------------------------------
    output$cases_note <- renderUI({
      n <- nrow(data())
      if (n > 1000) p(class = "c-hint", t_("Se muestran los primeros %s de %s casos.", fmt_int(1000), fmt_int(n)))
    })
    output$cases <- reactable::renderReactable({
      d <- utils::head(data(), 1000)
      for (v in names(d)) if (is.factor(d[[v]])) d[[v]] <- as.character(d[[v]])
      reactable::reactable(d, searchable = TRUE, compact = TRUE, striped = TRUE, highlight = TRUE,
                           defaultPageSize = 15, resizable = TRUE, wrap = FALSE, language = reactable_es(),
                           defaultColDef = reactable::colDef(minWidth = 110,
                             na = "—", headerStyle = list(background = "#F5F5F5")))
    })

    # Filtros ------------------------------------------------------------------------------
    output$filter_preview <- renderUI({
      e <- trimws(input$filter_expr %||% "")
      if (!nzchar(e)) return(NULL)
      r <- tryCatch(eval_safe(e, data()), error = function(err) err)
      if (inherits(r, "error")) return(div(class = "c-msg-error mb-2", error_es(r)))
      if (!is.logical(r)) return(div(class = "c-msg-error mb-2", t_("La condición debe dar verdadero o falso.")))
      div(class = "c-stats mb-3", t_("Se quedarían "), tags$strong(fmt_int(sum(r, na.rm = TRUE))), t_(" de "),
          fmt_int(nrow(data())), t_(" casos."))
    })

    observeEvent(input$filter_apply, {
      e <- trimws(input$filter_expr %||% "")
      if (!nzchar(e)) return()
      if (ctx$add_step(list(op = "filter", expr = e))) updateTextInput(session, "filter_expr", value = "")
    })

    output$filters <- renderUI({
      r <- proj$recipe
      idx <- which(vapply(r, function(s) s$op == "filter", logical(1)))
      if (!length(idx)) return(p(class = "c-hint", t_("No hay filtros: se usan todos los casos.")))
      tags$ul(class = "list-unstyled", lapply(idx, function(i) tags$li(class = "d-flex justify-content-between mb-2",
        tags$code(r[[i]]$expr),
        if (ctx$can_edit()) tags$a(href = "#", onclick = sprintf("caringAction('%s', %d, 'remove', event)", ns("hist"), i), t_("quitar")))))
    })
  })
}

recode_ui <- function(ns, d, v) {
  x <- d[[v]]
  if (is.numeric(x)) {
    tagList(
      p(class = "c-hint", t_("Convierte la variable numérica en categorías (tramos). Escribe dónde empieza cada tramo.")),
      textInput(ns("cuts"), t_("Puntos de corte"), placeholder = t_("Por ejemplo: 35, 55")),
      div(class = "d-flex align-items-end flex-wrap gap-2 mb-2",
        div(style = "width:110px", numericInput(ns("cut_n"), t_("Tramos"), value = 4, min = 2, max = 20)),
        div(class = "c-hint mb-3", t_("Proponer: "),
          actionLink(ns("cut_iguales"), t_("de igual amplitud")), " · ",
          actionLink(ns("cut_cuantiles"), t_("con los mismos casos")), " · ",
          actionLink(ns("cut_redondos"), t_("con cortes redondos")))),
      uiOutput(ns("cut_preview")),
      plotOutput(ns("cut_hist"), height = "150px"),
      textInput(ns("recode_name"), t_("Nombre de la nueva variable"), value = paste0(v, "_tramos")),
      actionButton(ns("do_recode"), t_("Crear variable"), class = "btn-primary w-100")
    )
  } else if (is.factor(x)) {
    tagList(
      p(class = "c-hint", t_("Arrastra las categorías a los grupos. Se crea una variable nueva y la original no se toca.")),
      uiOutput(ns("recode_groups")),
      radioButtons(ns("others"), t_("Las categorías sin agrupar…"),
                   t_n(c("pasan a ser perdidos" = "na", "se mantienen como están" = "keep")), inline = TRUE),
      textInput(ns("recode_name"), t_("Nombre de la nueva variable"), value = paste0(v, "_r")),
      actionButton(ns("do_recode"), t_("Crear variable"), class = "btn-primary w-100")
    )
  } else {
    p(class = "c-hint", t_("Para recodificar una variable de texto, cámbiala antes a categórica en la pestaña Tipo."))
  }
}

missing_ui <- function(ns, x, marcados = character()) {
  poner <- if (is.factor(x) && !nlevels(x)) {
    p(class = "c-hint", t_("Esta variable no tiene ninguna categoría con datos."))
  } else if (is.factor(x)) {
    tb <- table(x)
    tagList(
      p(class = "c-hint", t_("Marca las categorías que en realidad son no-respuesta (No sabe, No contesta…).")),
      checkboxGroupInput(ns("missing_levels"), NULL,
                         choiceNames = paste0(names(tb), " (", as.integer(tb), ")"), choiceValues = names(tb)),
      actionButton(ns("do_missing"), t_("Marcar como perdidos"), class = "btn-primary w-100")
    )
  } else if (is.numeric(x)) {
    # Solo se proponen los códigos separados del resto de valores (99 en una escala de
    # 1 a 10) o etiquetados como no-respuesta; un 99 en unos ingresos de 6 a 186 no.
    sospechosos <- suspicious_codes(x)
    tagList(
      p(class = "c-hint", t_("Escribe los códigos que significan «sin respuesta», separados por comas.")),
      if (length(sospechosos)) div(class = "c-stats mb-2", t_("Posibles códigos de no-respuesta en los datos: "),
                                   tags$strong(paste(sospechosos, collapse = ", ")), " · ",
                                   tags$a(href = "#", onclick = sprintf(
                                     "event.preventDefault(); var i=document.getElementById('%s'); i.value='%s'; $(i).trigger('change');",
                                     ns("missing_values"), paste(sospechosos, collapse = ", ")), "usar estos")),
      textInput(ns("missing_values"), t_("Valores"), value = "", placeholder = t_("por ejemplo, 98, 99")),
      actionButton(ns("do_missing"), t_("Marcar como perdidos"), class = "btn-primary w-100")
    )
  } else {
    p(class = "c-hint", t_("Cambia primero el tipo de la variable."))
  }
  # Pasar los perdidos (los del archivo y los marcados aquí) a una categoría con nombre, para
  # que salgan en las tablas; solo en variables categóricas
  n_na <- sum(is.na(x))
  nombrar <- if (!n_na) NULL else if (is.factor(x)) {
    tagList(tags$hr(),
      tags$strong(t_("Dar nombre a los perdidos")),
      p(class = "c-hint", fmt_int(n_na), if (n_na == 1) t_(" caso perdido pasa") else t_(" casos perdidos pasan"),
        t_(" a ser una categoría más, y saldrá en las tablas. "),
        if (is.ordered(x)) t_("La variable dejará de ser ordinal, porque esta categoría no tiene lugar en la escala. "),
        t_("Para volver atrás, quita el paso del historial.")),
      textInput(ns("na_name"), t_("Nombre de la categoría"), value = t_("NS/NC")),
      actionButton(ns("do_na_label"), t_("Convertir los perdidos en categoría"), class = "btn-outline-primary w-100"))
  } else if (is.numeric(x)) {
    tagList(tags$hr(),
      p(class = "c-hint", t_("Para que los perdidos salgan como una categoría en las tablas, cambia antes el tipo de la "),
        t_("variable a categórica en la pestaña Tipo.")))
  }
  recuperar <- if (length(marcados)) tagList(tags$hr(),
    tags$strong(t_("Marcados como perdidos")),
    p(class = "c-hint", t_("Valores que has declarado perdidos en esta variable. Marca los que quieras "),
      t_("recuperar para que vuelvan a analizarse.")),
    checkboxGroupInput(ns("restore_values"), NULL, choices = marcados),
    actionButton(ns("do_restore"), t_("Recuperar como valores válidos"), class = "btn-outline-primary w-100"))
  tagList(poner, nombrar, recuperar)
}

type_ui <- function(ns, x) {
  tipo <- var_type(x)
  tagList(
    radioButtons(ns("new_type"), t_("Tipo de variable"),
      t_n(c("Categórica (sin orden)" = "categórica", "Ordinal (categorías con orden)" = "ordinal",
        "Numérica" = "numérica", "Texto" = "texto")), selected = if (tipo == "fecha") "texto" else tipo),
    actionButton(ns("do_type"), t_("Cambiar tipo"), class = "btn-primary w-100 mb-3"),
    if (is.factor(x)) tagList(
      tags$hr(),
      tags$strong(t_("Orden de las categorías")),
      p(class = "c-hint", t_("Arrastra para ordenarlas. Este orden se usa en tablas y gráficos.")),
      div(class = "c-bucket", sortable::rank_list(text = NULL, labels = levels(x), input_id = ns("level_order"))),
      actionButton(ns("do_levels"), t_("Guardar orden"), class = "btn-light-c w-100")
    )
  )
}

parse_numbers <- function(x) {
  if (is.null(x) || !nzchar(trimws(x))) return(numeric())
  p <- trimws(strsplit(x, "[;,]\\s*|\\s+")[[1]])
  p <- gsub(",", ".", p)
  n <- suppressWarnings(as.numeric(p[nzchar(p)]))
  n[!is.na(n)]
}

reactable_es <- function() {
  reactable::reactableLang(
    searchPlaceholder = t_("Buscar…"), noData = t_("Sin resultados"), pageInfo = t_("{rowStart}–{rowEnd} de {rows}"),
    pagePrevious = t_("‹ Anterior"), pageNext = t_("Siguiente ›"), pageSizeOptions = t_("Mostrar {rows}"))
}

# Ordenación con memoria: al pulsar una columna, los empates se resuelven por las columnas
# ordenadas antes (hasta 3), en vez de volver al orden original. Mayús+clic sigue funcionando.
# Mientras haya una ordenación aparece encima de la tabla un botón «Orden original» que la quita.
reactable_sort_memoria <- function(tabla) {
  htmlwidgets::onRender(tabla, "function(el) {
    var id = el.id, hist = [], intentos = 0;
    var btn = el.parentNode.querySelector('button.c-sort-reset[data-for=\"' + id + '\"]');
    if (!btn) {
      btn = document.createElement('button');
      btn.type = 'button';
      btn.className = 'btn btn-link btn-sm c-sort-reset';
      btn.setAttribute('data-for', id);
      btn.style.cssText = 'padding:0 0 4px;font-size:12.5px';
      btn.textContent = '↺ Orden original';
      el.parentNode.insertBefore(btn, el);
    }
    btn.hidden = true;
    btn.onclick = function() { hist = []; Reactable.getInstance(id).setSortBy([]); };
    function enganchar() {
      var inst = null;
      try { inst = Reactable.getInstance(id); } catch (e) {}
      if (!inst) { if (intentos++ < 50) setTimeout(enganchar, 100); return; }
      Reactable.onStateChange(id, function(state) {
        var s = state.sorted || [];
        btn.hidden = s.length === 0;
        if (s.length !== 1) { hist = s.slice(0, 3); return; }
        var p = s[0];
        hist = [p].concat(hist.filter(function(h) { return h.id !== p.id; })).slice(0, 3);
        if (hist.length > 1) Reactable.getInstance(id).setSortBy(hist);
      });
    }
    enganchar();
  }")
}
