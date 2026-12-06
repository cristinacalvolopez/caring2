# Ayudas para probar las tablas del paso Analizar (las usan varios ficheros de pruebas).

# El módulo entero: crear la red, ver las tablas comunes y guardarlas como resultado.
# `tablas` es una lista nombrada (clave de la tabla → medidas marcadas, o NULL para todas).
probar_tabla_modulo <- function(entradas, tablas, dir) {
  d <- read_any(demo_sav())
  proj <- shiny::reactiveValues(recipe = list(), original = d, dir = dir)
  estado <- shiny::reactiveValues(redes_preset = NULL)
  cambios <- 0
  html <- NULL
  ctx <- list(data = shiny::reactive(d), proj = proj, state = estado, can_edit = shiny::reactive(TRUE),
              results_changed = function() cambios <<- cambios + 1)
  shiny::testServer(mod_redes_server, args = list(ctx = ctx), {
    do.call(session$setInputs, c(entradas, list(go = 1)))
    html <<- as.character(output$net_tabla$html)
    for (k in names(tablas)) {
      sel <- list(tablas[[k]]); names(sel) <- paste0("tabla_cols_", k)
      do.call(session$setInputs, sel)
      expect_true(nzchar(as.character(output[[paste0("tabla_hint_", k)]]$html)))
      inp <- list(1); names(inp) <- paste0("add_tabla_", k)
      do.call(session$setInputs, inp)
    }
  })
  list(res = list_results(dir), cambios = cambios, dir = dir, html = html)
}
