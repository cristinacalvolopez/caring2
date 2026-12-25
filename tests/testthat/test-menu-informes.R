# El menú del paso Informes, en la barra azul, lista los documentos del proyecto.

# Módulo Informes abierto en `dir`, con permiso de solo lectura (abrir un documento no escribe nada).
ctx_menu <- function(dir) {
  list(proj = shiny::reactiveValues(dir = dir, id = "p1", version = 0, results_version = 0, recipe = list(),
                                    info = list(nombre = "demo"), permiso = "lector"),
       state = shiny::reactiveValues(step = "datos", goto_step = NULL, user = list(id = "u", rol = "usuario")),
       con = NULL, can_edit = shiny::reactive(FALSE), data = shiny::reactive(data.frame(x = 1)),
       base_url = shiny::reactive(""), results_changed = function() NULL)
}

test_that("el menú de Informes lleva las diapositivas y los informes del proyecto, y abre el elegido", {
  dir <- withr::local_tempdir("caring-menu-")
  diapos <- new_document("Ventas <b>2026</b>", "slides"); save_document(dir, diapos)
  informe <- new_document("Memoria anual", "report"); save_document(dir, informe)

  shiny::testServer(mod_informes_server, args = list(ctx = ctx_menu(dir)), {
    html <- paste(output$menu_docs$html, collapse = "")
    expect_match(html, "Diapositivas")
    expect_match(html, "Informes")
    expect_match(html, informe$id)
    expect_match(html, "Ventas &lt;b&gt;2026", fixed = TRUE)   # el título se escapa
    expect_false(grepl("<b>2026", html, fixed = TRUE))

    session$setInputs(open_doc = "000000000000")               # un documento que no existe: nada
    expect_null(ctx$state$goto_step)
    session$setInputs(open_doc = informe$id)
    expect_equal(ctx$state$goto_step, "informes")
  })
})

test_that("sin documentos, el menú de Informes solo tiene las dos opciones de crear", {
  dir <- withr::local_tempdir("caring-menu-")
  shiny::testServer(mod_informes_server, args = list(ctx = ctx_menu(dir)), {
    expect_length(output$menu_docs$html %||% "", 1)
    expect_false(grepl("dropdown-item", paste(output$menu_docs$html, collapse = "")))
  })
  barra <- as.character(steps_nav())
  expect_match(barra, "project-informes-menu_docs")
  expect_match(barra, "Nuevas diapositivas")
})
