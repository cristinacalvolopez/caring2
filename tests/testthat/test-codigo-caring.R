# La versión corta del «Código R» (con caring2) y la ventana con las dos versiones
test_that("el código con caring2 de tablas y gráficos se ejecuta y da lo que se ve, también con conjuntos", {
  receta <- list(list(op = "mrset", name = "medios", label = "Medios", type = "dicotomias",
                      vars = c("internet", "prensa", "tv"), value = "Sí"))
  d <- apply_recipe(read_any(demo_sav()), receta)
  casos <- list(list(mode = "one", v1 = "educacion", weight = "peso", chart = "barras_h", ic = TRUE),
                list(mode = "two", v1 = "mr:medios", v2 = "region", pct = "col"),
                list(mode = "three", v1 = "educacion", v2 = "genero", v3 = "region", filas = "educacion", columnas = "genero"))
  env <- new.env()
  eval(parse(text = recipe_to_code(receta, demo_sav()), encoding = "UTF-8"), env)
  for (sp in casos) {
    sp$nombres <- "etiqueta"
    visto <- suppressWarnings(explore_from_spec(d, sp))
    for (que in c("tabla", "grafico")) {
      codigo <- codigo_caring(d, sp, que)
      e <- new.env(parent = globalenv())
      e$datos <- env$datos
      # el paquete ya está cargado en las pruebas: `library()` no hace falta y `:::` se resuelve aquí
      sin <- sub("library(caring2)", "", codigo, fixed = TRUE)
      sin <- gsub("caring2:::explore_from_spec", "explorar", sin, fixed = TRUE)
      e$explorar <- explore_from_spec
      old <- options(caring.nombres = NULL)
      salida <- suppressWarnings(eval(parse(text = sin, encoding = "UTF-8"), e))
      options(old)
      if (que == "tabla") expect_equal(salida, visto$table, info = codigo) else expect_s3_class(salida, "ggplot")
    }
  }
})

test_that("la ventana «Código R» trae las dos versiones, cada una con su botón de copiar", {
  html <- as.character(modal_codigo(shiny::NS("x"), "Título", "Ayuda", caring = "uno <- 1", nativo = "dos <- 2"))
  for (t in c("Con caring2", "Código nativo", "uno &lt;- 1", "dos &lt;- 2", 'data-codigo="x-codigo_caring"',
              'data-codigo="x-codigo_nativo"', "caringCopiar(this)")) expect_match(html, t, fixed = TRUE)
})
