# Volver al mismo sitio tras un corte o una recarga --------------------------------------------
# Si se corta la conexión (equipo suspendido, cambio de red…), al volver a conectar empieza una sesión nueva, sin
# memoria de la anterior. Por eso el navegador guarda dónde está cada cual (página, proyecto, paso y la opción del
# paso) y, una vez reconocido, se le devuelve allí. Las variables elegidas no se guardan.
# La otra mitad está en caring.js: guardar el sitio, avisar del corte y volver a conectar.

# Control que tiene la opción elegida en cada paso (en Informes, el documento abierto)
control_de_paso <- c(datos = "project-datos-view", explorar = "project-explorar-mode",
                     redes = "project-redes-type", informes = "project-informes-doc")

# Se llama desde app_server. Va anotando el sitio en el navegador y devuelve la función que, con el usuario ya
# reconocido, le lleva al que tenía (solo la primera vez en cada conexión).
volver_server <- function(input, session, con, state, open_project) {
  opcion_pendiente <- reactiveVal(NULL)
  usado <- FALSE

  observe({
    u <- state$user
    pagina <- state$page
    req(u, pagina %in% c("projects", "project", "admin", "account"))
    lugar <- list(usuario = u$id, pagina = pagina)
    if (pagina == "project" && !is.null(state$project)) {
      lugar <- c(lugar, list(proyecto = state$project, paso = state$step,
                             opcion = input[[control_de_paso[[state$step]]]]))
    }
    session$sendCustomMessage("caring-lugar", lugar)
  })

  # La opción se pone cuando su control ya está en la página (y, en Informes, tiene sus documentos)
  observe({
    p <- opcion_pendiente()
    req(p)
    id <- control_de_paso[[p$paso]]
    req(isTruthy(input[[id]]))
    opcion_pendiente(NULL)
    if (p$paso %in% c("datos", "explorar")) updateRadioButtons(session, id, selected = p$opcion)
    else updateSelectInput(session, id, selected = p$opcion)
  })

  # Lo que llega es lo que había guardado el navegador: se comprueba todo antes de usarlo
  uno <- function(x) is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x)
  function(u) {
    if (usado) return(invisible(FALSE))
    usado <<- TRUE
    l <- isolate(input$lugar_previo)
    if (!is.list(l) || !identical(l$usuario, u$id) || !uno(l$pagina)) return(invisible(FALSE))
    if (l$pagina == "admin" && identical(u$rol, "admin")) state$page <- "admin"
    if (l$pagina == "account") state$page <- "account"
    if (l$pagina != "project" || !uno(l$proyecto) || is.null(project_access(con, u$id, l$proyecto))) {
      return(invisible(TRUE))
    }
    open_project(l$proyecto)
    if (uno(l$paso) && l$paso %in% names(step_defs)) {
      state$step_on_open <- l$paso
      # en Informes la opción es un documento; si ya no existe, el selector no lo admite y queda el primero
      if (uno(l$opcion) && (l$paso == "informes" || l$opcion %in% step_options(l$paso))) {
        opcion_pendiente(list(paso = l$paso, opcion = l$opcion))
      }
    }
    invisible(TRUE)
  }
}
