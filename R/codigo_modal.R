# Las ventanas «Código R»: el código con su botón para llevarlo al portapapeles

# Un bloque de código con su botón «Copiar». `id` tiene que ser único en la página.
bloque_codigo <- function(id, codigo) {
  shiny::tagList(
    shiny::div(class = "d-flex justify-content-end mb-1",
      shiny::tags$button(type = "button", class = "btn btn-light-c btn-sm", `data-codigo` = id,
                         onclick = "caringCopiar(this)", t_("Copiar al portapapeles"))),
    shiny::tags$pre(id = id, class = "c-code", tabindex = "0", codigo))
}

# La ventana con las dos versiones: la corta, con caring2, y la nativa (solo R, ggplot2 o netCoin)
modal_codigo <- function(ns, titulo, ayuda, caring, nativo) {
  shiny::modalDialog(title = titulo, size = "l", easyClose = TRUE,
    shiny::p(class = "c-hint", ayuda),
    shiny::tabsetPanel(type = "pills",
      shiny::tabPanel(t_("Con caring2"), value = "caring2", bloque_codigo(ns("codigo_caring"), caring)),
      shiny::tabPanel(t_("Código nativo"), value = "nativo", bloque_codigo(ns("codigo_nativo"), nativo))),
    footer = shiny::modalButton(t_("Cerrar")))
}
