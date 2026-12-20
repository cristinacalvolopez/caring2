# Ayuda para probar el módulo Informes (la usan varios ficheros de pruebas).

# Módulo Informes con un proyecto y un documento ya abiertos; `edita` fija el permiso de quien actúa.
# Sin `con`, las acciones que tocan la base de datos (touch_project al guardar) fallan después de guardar el archivo.
probar_informes <- function(dir, doc, edita, codigo, con = NULL, id = "p1") {
  proj <- shiny::reactiveValues(dir = dir, id = id, version = 0, results_version = 0, recipe = list(),
                                info = list(nombre = "demo"), permiso = if (edita) "editor" else "lector")
  estado <- shiny::reactiveValues(step = "informes", user = list(id = "u", rol = "usuario"))
  cambios <- 0
  ctx <- list(proj = proj, state = estado, con = con, can_edit = shiny::reactive(edita),
              data = shiny::reactive(data.frame(x = 1)), base_url = shiny::reactive(""),
              results_changed = function() cambios <<- cambios + 1)
  shiny::testServer(mod_informes_server, args = list(ctx = ctx), {
    session$setInputs(doc = doc$id)
    codigo(session)
  })
  invisible(cambios)
}
