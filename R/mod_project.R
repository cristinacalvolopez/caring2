# Proyecto abierto: barra del proyecto + los cuatro módulos (los pasos van en la barra azul) ---

mod_project_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "c-projectbar",
      div(style = "min-width:200px",
        div(class = "pname", textOutput(ns("name"), inline = TRUE)),
        div(class = "small-2", textOutput(ns("status"), inline = TRUE))),
      div(class = "c-projectactions d-flex gap-2 flex-wrap",
        conditionalPanel("output.en_datos", ns = ns,
          div(class = "d-flex gap-2 flex-wrap",
            actionButton(ns("code"), t_("Código R"), class = "btn-light-c"),
            div(class = "dropdown",
              tags$button(class = "btn btn-light-c dropdown-toggle", type = "button", `data-bs-toggle` = "dropdown",
                          t_("Descargar datos")),
              tags$ul(class = "dropdown-menu",
                tags$li(downloadLink(ns("dl_sav"), "SPSS (.sav)", class = "dropdown-item")),
                tags$li(downloadLink(ns("dl_dta"), "Stata (.dta)", class = "dropdown-item")),
                tags$li(downloadLink(ns("dl_rds"), "R (.rds)", class = "dropdown-item")),
                tags$li(downloadLink(ns("dl_csv"), "CSV (.csv)", class = "dropdown-item")),
                tags$li(tags$hr(class = "dropdown-divider")),
                tags$li(downloadLink(ns("dl_project"), t_("Proyecto completo (.caring)"), class = "dropdown-item",
                                     title = t_("Datos, cambios, resultados e informes, para abrirlo en otro caring2"))))))),
        uiOutput(ns("comments_btn"), inline = TRUE))
    ),
    bslib::navset_hidden(id = ns("panels"),
      bslib::nav_panel_hidden("datos", mod_datos_ui(ns("datos"))),
      bslib::nav_panel_hidden("explorar", mod_explorar_ui(ns("explorar"))),
      bslib::nav_panel_hidden("redes", mod_redes_ui(ns("redes"))),
      bslib::nav_panel_hidden("informes", mod_informes_ui(ns("informes")))
    )
  )
}

mod_project_server <- function(id, con, state, base_url = reactive("")) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    proj <- reactiveValues(id = NULL, dir = NULL, permiso = NULL, info = NULL,
                           original = NULL, recipe = list(), version = 0, saved = NULL,
                           results_version = 0)

    # Carga del proyecto cuando cambia state$project
    observeEvent(state$project, {
      pid <- state$project
      req(pid, state$user)
      perm <- project_access(con, state$user$id, pid)
      if (is.null(perm)) { showNotification(t_("No tienes acceso a este proyecto."), type = "error"); return() }
      dir <- project_path(con, pid)
      d <- tryCatch(withProgress(message = t_("Abriendo el proyecto…"), value = 0.5,
                                 read_any_app(project_original(dir))),
                    error = function(e) { notify_error(e); NULL })
      req(d)
      proj$id <- pid; proj$dir <- dir; proj$permiso <- perm
      proj$info <- get_project(con, pid)
      proj$original <- d
      proj$recipe <- read_recipe(dir)
      proj$saved <- Sys.time()
      proj$version <- proj$version + 1
      proj$results_version <- proj$results_version + 1
      state$step <- state$step_on_open %||% "datos"
      bslib::nav_select("panels", state$step)
      state$project_loaded <- Sys.time()
    }, ignoreNULL = TRUE)

    # Datos de trabajo = original + receta
    data <- reactive({
      proj$version
      req(proj$original)
      tryCatch(apply_recipe(proj$original, proj$recipe, proj$dir), error = function(e) {
        notify_error(t_("Error al aplicar los cambios: %s", error_es(e)))
        proj$original
      })
    })

    # Añade un paso a la receta (comprueba permisos y que el paso funciona)
    add_step <- function(step) {
      if (!can_edit(proj$permiso)) { showNotification(t_("Este proyecto es de solo lectura."), type = "error"); return(FALSE) }
      test <- tryCatch(apply_step(data(), step, proj$dir), error = function(e) e)
      if (inherits(test, "error")) { notify_error(test); return(FALSE) }
      proj$recipe <- c(proj$recipe, list(step))
      persist()
      TRUE
    }
    # Pasos que guardan un estado completo (grupos de variables, ocultas): si el último
    # paso es del mismo tipo, se sustituye en vez de añadir otro.
    # same(prev): si el último paso cuenta como el mismo (por defecto, el mismo tipo de paso)
    upsert_step <- function(step, same = function(prev) identical(prev$op, step$op)) {
      if (!can_edit(proj$permiso)) { showNotification(t_("Este proyecto es de solo lectura."), type = "error"); return(FALSE) }
      r <- proj$recipe
      n <- length(r)
      if (n && isTRUE(same(r[[n]]))) {
        nr <- r; nr[[n]] <- step
        test <- tryCatch(apply_recipe(proj$original, nr, proj$dir), error = function(e) e)
        if (inherits(test, "error")) { notify_error(test); return(FALSE) }
        proj$recipe <- nr
        persist()
        return(TRUE)
      }
      add_step(step)
    }
    set_recipe <- function(recipe) {
      if (!can_edit(proj$permiso)) return(FALSE)
      proj$recipe <- recipe
      persist()
      TRUE
    }
    persist <- function() {
      write_recipe(proj$dir, proj$recipe)
      d <- data_try()
      db_run(con, "UPDATE projects SET n_casos = ?, n_vars = ? WHERE id = ?", list(nrow(d), ncol(d), proj$id))
      touch_project(con, proj$id)
      proj$saved <- Sys.time()
      proj$version <- proj$version + 1
    }
    data_try <- function() tryCatch(apply_recipe(proj$original, proj$recipe, proj$dir), error = function(e) proj$original)
    results_changed <- function() {
      touch_project(con, proj$id)
      proj$results_version <- proj$results_version + 1
      proj$saved <- Sys.time()
    }

    ctx <- list(con = con, state = state, proj = proj, data = data, add_step = add_step, upsert_step = upsert_step,
                base_url = base_url,
                set_recipe = set_recipe, results_changed = results_changed,
                can_edit = reactive(can_edit(proj$permiso)))

    mod_datos_server("datos", ctx)
    mod_explorar_server("explorar", ctx)
    mod_redes_server("redes", ctx)
    mod_informes_server("informes", ctx)

    # Barra del proyecto
    output$name <- renderText({ proj$version; proj$info$nombre %||% "" })
    output$status <- renderText({
      invalidateLater(30000)
      req(proj$saved)
      ro <- if (!can_edit(proj$permiso)) t_("Solo lectura · ") else ""
      d <- data()
      # con filtros activos: los casos que hay en total y, entre paréntesis, los que deja el filtro
      f <- filtrado()
      casos <- if (is.null(f)) nrow(d) else f$total
      paste0(ro, t_("%s casos%s · %s variables · guardado %s", fmt_int(casos),
             if (is.null(f)) "" else paste0(" (", f$nombre, ": ", fmt_int(nrow(d)), ")"), ncol(d),
             time_ago(format(proj$saved, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))))
    })
    filtrado <- reactive({
      proj$version
      req(proj$original)
      filtro_resumen(proj$original, proj$recipe, proj$dir)
    })
    # «Código R» y «Descargar datos» son del paso Datos
    output$en_datos <- reactive(identical(state$step, "datos"))
    outputOptions(output, "en_datos", suspendWhenHidden = FALSE)

    observeEvent(input$step, {
      state$step <- input$step
      bslib::nav_select("panels", input$step)
    })
    # Opción elegida en el menú de un paso: se va al paso y se cambia el mismo control que hay en su pantalla
    observeEvent(input$step_opt, {
      o <- input$step_opt
      req(o$step %in% names(step_defs), o$value %in% step_options(o$step))
      state$step <- o$step
      bslib::nav_select("panels", o$step)
      switch(o$step,
        datos = updateRadioButtons(session, "datos-view", selected = o$value),
        explorar = updateRadioButtons(session, "explorar-mode", selected = o$value),
        redes = updateSelectInput(session, "redes-type", selected = o$value),
        informes = state$informes_nuevo <- o$value)
    })
    observeEvent(state$goto_step, {
      req(state$goto_step)
      state$step <- state$goto_step
      bslib::nav_select("panels", state$goto_step)
      state$goto_step <- NULL
    })

    # Comentarios (solo en proyectos compartidos) ------------------------------------------------
    comments_v <- reactiveVal(0)
    output$comments_btn <- renderUI({
      comments_v(); proj$version
      req(proj$id, state$user)
      invalidateLater(60000)
      if (!project_is_shared(con, proj$id)) return(NULL)
      n <- unread_comments(con, proj$id, state$user$id)
      actionButton(ns("comments"), tagList(t_("Comentarios"), if (n > 0) span(class = "c-badge", `aria-label` = t_("%s sin leer", n), n)),
                   class = "btn-light-c")
    })
    comments_modal <- function() {
      cs <- list_comments(con, proj$id)
      owner <- identical(proj$permiso, "propietario")
      showModal(modalDialog(title = t_("Comentarios del proyecto"), easyClose = TRUE, size = "l",
        p(class = "c-hint", t_("Los ven todas las personas con acceso al proyecto.")),
        div(class = "c-comments",
          if (!nrow(cs)) p(class = "c-hint", t_("Todavía no hay comentarios."))
          else lapply(seq_len(nrow(cs)), function(i) div(class = paste("c-comment", if (identical(cs$user_id[i], state$user$id)) "mine"),
            div(class = "c-comment-head", tags$strong(cs$autor[i]), span(class = "small-2", time_ago(cs$creado[i])),
              if (owner || identical(cs$user_id[i], state$user$id))
                tags$button(class = "btn-link-c small-2", type = "button", `aria-label` = t_("Borrar comentario"),
                            onclick = sprintf("caringAction('%s', '%s', 'del', event)", ns("comment_act"), cs$id[i]), t_("Borrar"))),
            div(class = "c-comment-text", cs$texto[i])))),
        textAreaInput(ns("comment_text"), t_("Nuevo comentario"), rows = 3, width = "100%",
                      placeholder = t_("Por ejemplo: he recodificado la edad en tramos; revisad la red de la diapositiva 3.")),
        footer = tagList(modalButton(t_("Cerrar")), actionButton(ns("comment_send"), t_("Publicar"), class = "btn-primary"))))
      mark_comments_read(con, proj$id, state$user$id)
      comments_v(comments_v() + 1)
    }
    observeEvent(input$comments, comments_modal())
    observeEvent(input$comment_send, {
      req(project_access(con, state$user$id, proj$id))
      r <- add_comment(con, proj$id, state$user$id, input$comment_text)
      if (!r$ok) return(showNotification(r$error, type = "error"))
      comments_modal()
    })
    observeEvent(input$comment_act, {
      req(project_access(con, state$user$id, proj$id))
      req(input$comment_act$id)
      delete_comment(con, proj$id, input$comment_act$id, state$user$id, is_owner = identical(proj$permiso, "propietario"))
      comments_modal()
    })

    observeEvent(input$code, {
      code <- recipe_to_code(proj$recipe, proj$info$archivo)
      showModal(modalDialog(title = t_("Código R de la preparación de datos"), size = "l", easyClose = TRUE,
        p(class = "c-hint", t_("Este script reproduce todos los cambios que has hecho sobre los datos.")),
        bloque_codigo(session$ns("codigo_preparacion"), code),
        footer = tagList(downloadButton(ns("download_code"), t_("Descargar script"), class = "btn-primary", icon = NULL),
                         modalButton(t_("Cerrar")))))
    })

    output$download_code <- downloadHandler(
      filename = function() paste0(safe_filename(proj$info$nombre), "_preparacion.R"),
      content = function(file) writeLines(recipe_to_code(proj$recipe, proj$info$archivo), file, useBytes = TRUE)
    )

    for (fmt in c("sav", "dta", "rds", "csv")) local({
      f <- fmt
      output[[paste0("dl_", f)]] <- downloadHandler(
        filename = function() paste0(safe_filename(proj$info$nombre), ".", f),
        content = function(file) write_any(data(), file, f)
      )
      outputOptions(output, paste0("dl_", f), suspendWhenHidden = FALSE)
    })

    output$dl_project <- downloadHandler(
      filename = function() paste0(safe_filename(proj$info$nombre), ".caring"),
      content = function(file) withProgress(message = t_("Preparando el proyecto…"), value = 0.5, export_project(con, proj$id, file))
    )
    outputOptions(output, "dl_project", suspendWhenHidden = FALSE)

    invisible(proj)
  })
}

# Quita tildes y eñes sin depender de iconv (que varía entre sistemas).
strip_accents <- function(x) {
  x <- enc2utf8(as.character(x))
  chartr("áéíóúàèìòùâêîôûäëïöüñçÁÉÍÓÚÀÈÌÒÙÂÊÎÔÛÄËÏÖÜÑÇ",
         "aeiouaeiouaeiouaeiouncAEIOUAEIOUAEIOUAEIOUNC", x)
}

safe_filename <- function(x) {
  x <- strip_accents(x %||% "datos")
  x <- gsub("[^A-Za-z0-9_ -]", "", x)
  x <- gsub("\\s+", "_", trimws(x))
  if (is.na(x) || !nzchar(x)) "datos" else substr(x, 1, 80)
}

# Nombres válidos para SPSS/Stata: letras, números y _, empezando por letra.
ascii_names <- function(x) {
  x <- gsub("[^A-Za-z0-9_]", "_", strip_accents(x))
  x <- gsub("_+", "_", gsub("^_+|_+$", "", x))
  x[!nzchar(x)] <- "v"
  x <- ifelse(grepl("^[A-Za-z]", x), x, paste0("v", x))
  make.unique(substr(x, 1, 30), sep = "_")
}

# Exporta los datos de trabajo en el formato pedido conservando etiquetas.
# Los factores pasan a variables con etiquetas de valor (lo que entienden SPSS y Stata). Con ascii = TRUE
# los nombres de variable se pasan a ASCII (para programas que no admiten otros); con FALSE se conservan.
datos_a_haven <- function(d, ascii = TRUE) {
  for (v in names(d)) {
    x <- d[[v]]
    lab <- attr(x, "label", exact = TRUE)
    if (is.factor(x)) {
      codes <- as.integer(x)
      x <- haven::labelled(codes, labels = stats::setNames(seq_along(levels(x)), levels(x)))
    }
    if (!is.null(lab)) attr(x, "label") <- lab
    d[[v]] <- x
  }
  if (ascii) names(d) <- ascii_names(names(d))
  d
}

write_any <- function(d, file, format = "sav") {
  switch(format,
    sav = haven::write_sav(datos_a_haven(d), file),
    dta = haven::write_dta(datos_a_haven(d), file),
    rds = saveRDS(d, file),
    csv = utils::write.csv(d, file, row.names = FALSE, fileEncoding = "UTF-8", na = ""),
    stop(t_("Formato no admitido")))
  invisible(file)
}
