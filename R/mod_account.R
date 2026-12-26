# Mi cuenta (y registro desde el modo invitado) ------------------------------------------------

mod_account_ui <- function(id, user) {
  ns <- NS(id)
  guest <- identical(user$rol, "invitado")
  div(class = "c-main", style = "max-width:900px",
    div(class = "c-page-title", tags$h1(if (guest) t_("Crea tu cuenta") else t_("Mi cuenta"))),
    if (guest) div(class = "c-card c-card-pad",
      p(t_("Al crear la cuenta conservas los proyectos que has hecho como invitado.")),
      textInput(ns("g_name"), t_("Nombre")),
      textInput(ns("g_email"), t_("Correo electrónico")),
      passwordInput(ns("g_pw"), t_("Contraseña (mínimo 10 caracteres)")),
      passwordInput(ns("g_pw2"), t_("Repite la contraseña")),
      checkboxInput(ns("g_privacy"), HTML(t_("He leído la %s", paste0("<a href='#' onclick=\"Shiny.setInputValue('show_privacy', Date.now()); return false;\">", t_("política de privacidad"), "</a>")))),
      div(class = "c-msg-error", textOutput(ns("g_msg"))),
      actionButton(ns("g_create"), t_("Crear cuenta"), class = "btn-primary btn-lg-c"))
    else tagList(
      div(class = "c-card c-card-pad mb-4",
        tags$h2(t_("Datos personales")),
        textInput(ns("name"), t_("Nombre"), value = user$nombre),
        p(class = "c-hint", t_("Correo: %s", user$email)),
        actionButton(ns("save_name"), t_("Guardar"), class = "btn-primary")),
      div(class = "c-card c-card-pad mb-4",
        tags$h2(t_("Cambiar contraseña")),
        passwordInput(ns("pw_old"), t_("Contraseña actual")),
        passwordInput(ns("pw_new"), t_("Contraseña nueva (mínimo 10 caracteres)")),
        passwordInput(ns("pw_new2"), t_("Repite la contraseña nueva")),
        div(class = "c-msg-error", textOutput(ns("pw_msg"))),
        actionButton(ns("save_pw"), t_("Cambiar contraseña"), class = "btn-primary")),
      div(class = "c-card c-card-pad mb-4",
        tags$h2(t_("Tus datos")),
        p(class = "c-hint", t_("Descarga todos tus proyectos (datos originales, historial, resultados e informes) en un archivo .zip.")),
        downloadButton(ns("export_all"), t_("Descargar todo"), class = "btn-light-c", icon = NULL)),
      div(class = "c-card c-card-pad",
        tags$h2(style = "color:#B3261E", t_("Borrar la cuenta")),
        p(class = "c-hint", t_("Se borrarán tu cuenta y todos tus proyectos. Los proyectos que otras personas compartieron contigo no se borran.")),
        passwordInput(ns("del_pw"), t_("Escribe tu contraseña para confirmar")),
        actionButton(ns("delete"), t_("Borrar mi cuenta"), class = "btn-danger-c"))
    )
  )
}

mod_account_server <- function(id, con, state, on_logout, base_url = function() "") {
  moduleServer(id, function(input, output, session) {
    msg <- reactiveValues(g = "", pw = "")
    output$g_msg <- renderText(msg$g)
    output$pw_msg <- renderText(msg$pw)

    observeEvent(input$g_create, {
      if (!nzchar(trimws(input$g_name %||% ""))) { msg$g <- t_("Escribe tu nombre."); return() }
      if (!identical(input$g_pw, input$g_pw2)) { msg$g <- t_("Las contraseñas no coinciden."); return() }
      if (!isTRUE(input$g_privacy)) { msg$g <- t_("Tienes que aceptar la política de privacidad."); return() }
      if (!isTRUE(get_setting(con, "registro_abierto"))) { msg$g <- t_("El registro está cerrado."); return() }
      if (!rate_try(con, "registro", ip = client_ip_session(session), correo = input$g_email %||% "")) {
        msg$g <- t_(rate_limit_msg); return()
      }
      # Igual que el registro normal: con la verificación activa la cuenta nace pendiente y no se
      # entra hasta confirmar el correo.
      verify <- isTRUE(get_setting(con, "verificar_correo"))
      r <- convert_guest(con, state$user$id, input$g_email, input$g_name, input$g_pw,
                         estado = if (verify) "pendiente" else "activo")
      if (!r$ok) { msg$g <- r$error; return() }
      if (verify) {
        if (!send_verification(con, r$id, base_url())) {
          revert_guest(con, r$id)
          msg$g <- t_("No hemos podido enviar el correo de confirmación. Inténtalo más tarde o avisa a la administración.")
          return()
        }
        msg$g <- ""
        on_logout()
        showModal(modalDialog(title = t_("Revisa tu correo"), easyClose = TRUE, footer = modalButton(t_("Entendido")),
          p(t_("Te hemos enviado un enlace para confirmar tu cuenta. Ábrelo y después inicia sesión: conservarás los proyectos que has hecho como invitado."))))
        return()
      }
      state$user <- get_user(con, state$user$id)
      state$page <- "projects"
      showNotification(t_("Cuenta creada. Tus proyectos ya están guardados."), type = "message")
    })

    observeEvent(input$save_name, {
      nm <- trimws(input$name %||% "")
      if (!nzchar(nm)) return()
      db_run(con, "UPDATE users SET nombre = ? WHERE id = ?", list(nm, state$user$id))
      state$user <- get_user(con, state$user$id)
      showNotification(t_("Nombre actualizado."), type = "message")
    })

    observeEvent(input$save_pw, {
      r <- change_password(con, state$user$id, input$pw_old, input$pw_new, input$pw_new2, keep_token = state$token)
      if (!r$ok) { msg$pw <- r$error; return() }
      msg$pw <- ""
      showNotification(t_("Contraseña cambiada. Se han cerrado tus sesiones en otros dispositivos."), type = "message")
    })

    output$export_all <- downloadHandler(
      filename = function() paste0("caring_mis_proyectos_", format(Sys.Date(), "%Y%m%d"), ".zip"),
      content = function(file) {
        src <- file.path(user_dir(state$user$id), "projects")
        tmp <- tempfile("export-"); dir.create(tmp)
        ps <- list_projects(con, state$user$id)
        ps <- ps[ps$permiso == "propietario", ]
        for (i in seq_len(nrow(ps))) {
          dst <- file.path(tmp, paste0(safe_filename(ps$nombre[i]), "_", substr(ps$id[i], 1, 6)))
          dir.create(dst)
          file.copy(list.files(file.path(src, ps$id[i]), full.names = TRUE), dst, recursive = TRUE)
        }
        old <- setwd(tmp); on.exit({ setwd(old); unlink(tmp, recursive = TRUE) })
        utils::zip(file, files = list.files(".", recursive = TRUE), flags = "-qr9X")
      })

    observeEvent(input$delete, {
      u <- get_user(con, state$user$id)
      if (!check_password(u$password_hash, input$del_pw %||% "")) {
        audit(con, u$id, "borrar_cuenta_fallido")
        return(showNotification(t_("La contraseña no es correcta."), type = "error"))
      }
      admins <- db_get(con, "SELECT COUNT(*) AS n FROM users WHERE rol = 'admin'")$n
      if (identical(state$user$rol, "admin") && admins <= 1) {
        return(showNotification(t_("Eres la única persona administradora: nombra a otra antes de borrar tu cuenta."), type = "error"))
      }
      delete_user(con, state$user$id)
      on_logout()
      showNotification(t_("Tu cuenta y tus datos se han borrado."), type = "message")
    })
  })
}
