# Administración de usuarios (solo rol admin) ---------------------------------------------------

mod_admin_ui <- function(id) {
  ns <- NS(id)
  div(class = "c-main",
    div(class = "c-page-title",
      div(tags$h1(t_("Usuarios")), div(class = "text-2", t_("Solo visible para el equipo de administración."))),
      actionButton(ns("invite"), t_("+ Invitar usuario"), class = "btn-primary")),
    uiOutput(ns("kpis")),
    div(class = "row g-4",
      div(class = "col-lg-8",
        div(class = "c-card c-card-pad",
          div(class = "c-rows-kbd", reactable::reactableOutput(ns("users"))),
          uiOutput(ns("user_actions")))),
      div(class = "col-lg-4",
        div(class = "c-card c-card-pad",
          tags$h2(t_("Ajustes de acceso")),
          uiOutput(ns("settings_form"))))
    )
  )
}

mod_admin_server <- function(id, con, state, base_url) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    v <- reactiveVal(0)
    is_admin <- reactive(identical(state$user$rol, "admin"))

    users <- reactive({ v(); state$page; req(is_admin()); list_users(con) })

    output$kpis <- renderUI({
      u <- users()
      act <- sum(!is.na(u$ultimo_acceso) & parse_utc(u$ultimo_acceso) > Sys.time() - 30 * 86400)
      shared <- db_get(con, "SELECT COUNT(DISTINCT project_id) AS n FROM project_members")$n
      guests <- db_get(con, "SELECT COUNT(*) AS n FROM users WHERE rol = 'invitado'")$n
      kp <- function(l, val, note) div(class = "c-kpi", div(class = "small-2", l), div(class = "v", val), div(class = "small-2", note))
      div(class = "c-kpis",
        kp(t_("Usuarios registrados"), fmt_int(nrow(u)), t_("%s invitados ahora", guests)),
        kp(t_("Activos (30 días)"), fmt_int(act), t_("sin contar invitados")),
        kp(t_("Entradas sin cuenta (30 días)"), fmt_int(guest_visits(con)), t_("una como mucho cada 30 minutos")),
        kp(t_("Proyectos guardados"), fmt_int(sum(u$proyectos)), t_("%s compartidos", shared)),
        kp(t_("Espacio usado"), fmt_bytes(sum(u$bytes)), t_("cuota por defecto %s MB", get_setting(con, "cuota_mb"))))
    })

    output$users <- reactable::renderReactable({
      u <- users()
      u$ultimo <- vapply(u$ultimo_acceso, function(x) if (is.na(x)) t_("Nunca") else time_ago(x), "")
      u$espacio <- vapply(u$bytes, fmt_bytes, "")
      u$rol_txt <- t_(c(admin = "Administración", usuario = "Usuario")[u$rol])
      reactable::reactable(u[c("nombre", "email", "rol_txt", "proyectos", "espacio", "entradas", "entradas_total", "ultimo", "estado")],
        selection = "single", searchable = TRUE, highlight = TRUE, compact = TRUE,
        onClick = reactable::JS(sprintf(
          "function(rowInfo) { rowInfo.toggleRowSelected(true); Shiny.setInputValue('%s', rowInfo.index + 1, {priority: 'event'}); }",
          ns("pick"))),
        language = reactable_es(), defaultPageSize = 15,
        columns = list(
          .selection = reactable::colDef(show = FALSE),
          nombre = reactable::colDef(name = t_("Nombre")), email = reactable::colDef(name = t_("Correo"), minWidth = 160),
          rol_txt = reactable::colDef(name = t_("Rol")), proyectos = reactable::colDef(name = t_("Proyectos"), align = "right"),
          espacio = reactable::colDef(name = t_("Espacio"), align = "right"),
          entradas = reactable::colDef(name = t_("Entradas (30 días)"), align = "right"),
          entradas_total = reactable::colDef(name = t_("Entradas (total)"), align = "right"), ultimo = reactable::colDef(name = t_("Último acceso")),
          estado = reactable::colDef(name = t_("Estado"), cell = function(x) span(class = paste("c-chip",
            switch(x, activo = "ok", pendiente = "warn", "err")), t_(x)))))
    })

    picked <- reactiveVal(NULL)
    observeEvent(input$pick, picked(input$pick))
    observeEvent(v(), picked(NULL), ignoreInit = TRUE)
    selected <- reactive({
      i <- picked()
      u <- users()
      if (length(i) && i <= nrow(u)) as.list(u[i, ]) else NULL
    })

    output$user_actions <- renderUI({
      s <- selected()
      if (is.null(s)) return(p(class = "c-hint mt-3", t_("Selecciona un usuario para cambiar su rol, su estado o su cuota.")))
      me <- identical(s$id, state$user$id)
      div(class = "mt-3 pt-3", style = "border-top:1px solid #E3E3E3",
        tags$h3(s$nombre, span(class = "small-2", paste0(" · ", s$email))),
        div(class = "row g-2 align-items-end",
          div(class = "col-sm-3", selectInput(ns("rol"), t_("Rol"), t_n(c("Usuario" = "usuario", "Administración" = "admin")), selected = s$rol)),
          div(class = "col-sm-3", selectInput(ns("estado"), t_("Estado"), t_n(c("Activo" = "activo", "Pendiente" = "pendiente", "Bloqueado" = "bloqueado")), selected = s$estado)),
          div(class = "col-sm-3", numericInput(ns("cuota"), t_("Cuota (MB)"), value = if (is.na(s$cuota_mb)) get_setting(con, "cuota_mb") else s$cuota_mb, min = 0)),
          div(class = "col-sm-3", actionButton(ns("save_user"), t_("Guardar"), class = "btn-primary w-100 mb-3"))),
        if (!me) actionButton(ns("delete_user"), t_("Borrar usuario y sus proyectos"), class = "btn-danger-c"),
        if (me) p(class = "c-hint", t_("Esta es tu cuenta: no puedes borrarla ni quitarte el rol desde aquí.")))
    })

    observeEvent(input$save_user, {
      s <- selected(); req(s, is_admin())
      me <- identical(s$id, state$user$id)
      update_user_admin(con, s$id, rol = if (me) NULL else input$rol, estado = if (me) NULL else input$estado,
                        cuota_mb = input$cuota)
      audit(con, state$user$id, "admin_usuario_modificado", s$id)
      v(v() + 1)
      showNotification(t_("Usuario actualizado."), type = "message")
    })

    observeEvent(input$delete_user, {
      s <- selected(); req(s)
      showModal(modalDialog(title = t_("Borrar usuario"), easyClose = TRUE,
        p(HTML(t_("Se borrarán la cuenta de %s y todos sus proyectos. No se puede deshacer.", as.character(tags$strong(s$email))))),
        footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("delete_ok"), t_("Borrar"), class = "btn-danger-c"))))
    })
    observeEvent(input$delete_ok, {
      s <- selected(); req(s, is_admin(), !identical(s$id, state$user$id))
      delete_user(con, s$id)
      removeModal(); v(v() + 1)
    })

    observeEvent(input$invite, {
      showModal(modalDialog(title = t_("Invitar usuario"), easyClose = TRUE,
        textInput(ns("inv_name"), t_("Nombre")), textInput(ns("inv_email"), t_("Correo")),
        selectInput(ns("inv_rol"), t_("Rol"), t_n(c("Usuario" = "usuario", "Administración" = "admin"))),
        p(class = "c-hint", t_("Recibirá un enlace para elegir su contraseña (caduca en 48 horas).")),
        footer = tagList(modalButton(t_("Cancelar")), actionButton(ns("inv_ok"), t_("Enviar invitación"), class = "btn-primary"))))
    })
    observeEvent(input$inv_ok, {
      req(is_admin())
      if (!rate_try(con, "invitar", admin = state$user$id)) {
        return(showNotification(t_("Has enviado demasiadas invitaciones en la última hora. Prueba de nuevo más tarde."), type = "error"))
      }
      r <- create_user(con, input$inv_email, input$inv_name, random_token(), rol = input$inv_rol)
      if (!r$ok) return(showNotification(r$error, type = "error"))
      tk <- create_token(con, r$id, "recuperar", hours = 48)
      enviado <- isTRUE(send_mail(normalize_email(input$inv_email), t_("Te han invitado a caring2"),
                t_("Hola %s,\n\nTe han creado una cuenta en caring2. Elige tu contraseña aquí (caduca en 48 horas):\n%s\n",
                   input$inv_name, paste0(base_url(), "?recuperar=", tk))))
      if (!enviado) {
        # Se deshace el alta para que se pueda repetir la invitación con el mismo correo.
        delete_user(con, r$id)
        return(showNotification(t_("No se ha podido enviar el correo, así que la invitación no se ha creado. Revisa la configuración del correo (ver la consola del servidor) e inténtalo otra vez."),
                                type = "error", duration = 15))
      }
      audit(con, state$user$id, "admin_invitacion", r$id)
      removeModal(); v(v() + 1)
      showNotification(t_("Invitación enviada."), type = "message")
    })

    output$settings_form <- renderUI({
      v(); req(is_admin())
      s <- get_settings(con)
      tagList(
        checkboxInput(ns("s_registro"), t_("Registro abierto (cualquiera puede crear una cuenta)"), s$registro_abierto),
        checkboxInput(ns("s_verificar"), t_("Verificar el correo al registrarse"), s$verificar_correo),
        numericInput(ns("s_max"), t_("Tamaño máximo por archivo de datos (MB)"), s$max_mb, min = 1, max = 100000),
        p(class = "c-hint", style = "margin-top:-8px",
          t_("Cada proyecto abierto ocupa en memoria entre 1 y 3 veces lo que pesa su archivo. "),
          t_("En el servidor, el límite de subida de Apache/nginx debe ser igual o mayor.")),
        numericInput(ns("s_cuota"), t_("Cuota por usuario (MB)"), s$cuota_mb, min = 10),
        numericInput(ns("s_invitados"), t_("Borrar proyectos de invitado tras (horas)"), s$invitados_horas, min = 1),
        numericInput(ns("s_inactivas"), t_("Avisar de cuentas inactivas tras (años)"), s$inactivas_anios, min = 1),
        actionButton(ns("save_settings"), t_("Guardar ajustes"), class = "btn-primary w-100"),
        if (identical(caring_config()$mail, "console"))
          p(class = "c-hint mt-2", HTML(t_("Modo local: los correos no se envían, se guardan en %s.", as.character(tags$code("storage/correo/")))))
      )
    })
    observeEvent(input$save_settings, {
      req(is_admin())
      set_setting(con, "registro_abierto", isTRUE(input$s_registro))
      set_setting(con, "verificar_correo", isTRUE(input$s_verificar))
      # una casilla vacía llega como NA: no se guarda y queda el valor que había
      numero <- function(clave, x, minimo) if (isTRUE(is.finite(x))) set_setting(con, clave, max(minimo, x))
      numero("max_mb", input$s_max, 1)
      apply_upload_limit(con)
      numero("cuota_mb", input$s_cuota, 10)
      if (isTRUE(input$s_max > input$s_cuota)) {
        showNotification(t_("Ojo: el tamaño máximo por archivo es mayor que la cuota por usuario."), type = "warning", duration = 8)
      }
      numero("invitados_horas", input$s_invitados, 1)
      numero("inactivas_anios", input$s_inactivas, 1)
      audit(con, state$user$id, "admin_ajustes")
      v(v() + 1)
      showNotification(t_("Ajustes guardados."), type = "message")
    })
  })
}
