
# Tabla conjunta en informes: cada elemento puede enseñar solo unas variables (por nombre).

vars3 <- c("internet", "genero", "educacion")

# Un proyecto de prueba con la tabla conjunta guardada como resultado, como la deja Explorar.
conjunta <- function(dir, vars = vars3) {
  d <- read_any(demo_sav())
  r <- explore_from_spec(d, list(mode = "one", v1 = vars[1], vars = vars))
  id <- save_result(dir, "tabla", r$title, list(table = r$table, subtitle = r$subtitle, stats = r$stats,
                                                spec = list(mode = "one", vars = vars)))
  list(id = id, tab = r$table, nombres = r$table[[1]][attr(r$table, "cabeceras")], r = load_result(dir, id))
}

# Un documento con un elemento por cada grupo de variables, cada uno en su página.
doc_con <- function(dir, id, grupos, tipo = "slides") {
  dir.create(file.path(dir, "informes"), showWarnings = FALSE)
  doc <- new_document("Conjunta", tipo)
  doc$pages <- lapply(grupos, function(v) {
    p <- page_template("contenido", tipo)
    p$elements <- list(c(el("result", 48, 120, 864, 380, ref = id), if (length(v)) list(vars = as.list(v))))
    p
  })
  doc
}

test_that("la tabla conjunta sabe qué variable es cada bloque y se recorta por nombre", {
  dir <- withr::local_tempdir()
  x <- conjunta(dir)
  expect_equal(attr(x$tab, "bloques"), vars3)
  una <- tabla_elemento(x$r, list(vars = list("genero")))
  expect_equal(attr(una, "bloques"), "genero")
  expect_equal(attr(una, "cabeceras"), 1L)
  expect_equal(una[[1]][1], x$nombres[2])
  expect_lt(nrow(una), nrow(x$tab))
  # en el orden de la tabla, no en el que se pidan
  dos <- tabla_elemento(x$r, list(vars = list("educacion", "internet")))
  expect_equal(dos[[1]][attr(dos, "cabeceras")], x$nombres[c(1, 3)])
  expect_identical(tabla_elemento(x$r, list()), x$r$object$table)       # sin elegir, entera
  expect_null(tabla_elemento(x$r, list(vars = list("no_existe"))))
  # el título de lo que se enseña
  expect_equal(titulo_elemento(x$r, una)$title, x$nombres[2])
  expect_equal(titulo_elemento(x$r, dos)$title, "Resumen de 2 variables")
  expect_equal(titulo_elemento(x$r, x$r$object$table)$title, x$r$title)
  expect_match(titulo_elemento(x$r, una)$subtitle, "^[0-9.]+ casos")
})

test_that("una tabla guardada antes toma las variables de su receta", {
  dir <- withr::local_tempdir()
  x <- conjunta(dir)
  attr(x$r$object$table, "bloques") <- NULL
  expect_equal(attr(tabla_con_bloques(x$r$object), "bloques"), vars3)
  expect_equal(tabla_elemento(x$r, list(vars = list("genero")))[[1]][1], x$nombres[2])
})

test_that("las variables de un elemento se guardan como lista, aunque sea una", {
  dir <- withr::local_tempdir()
  x <- conjunta(dir)
  doc <- doc_con(dir, x$id, list("genero", character()))
  save_document(dir, doc)
  leido <- load_document(dir, doc$id)
  expect_equal(leido$pages[[1]]$elements[[1]]$vars, list("genero"))
  expect_null(leido$pages[[2]]$elements[[1]]$vars)
  expect_identical(clean_document(leido), leido)
  expect_match(paste(readLines(doc_path(dir, doc$id), warn = FALSE), collapse = ""), '"vars":["genero"]', fixed = TRUE)
  expect_null(v_names(list(1, NA_character_)))
})

test_that("el editor recibe las variables que se pueden elegir", {
  dir <- withr::local_tempdir()
  x <- conjunta(dir)
  b <- editor_assets(dir, list_results(dir))$results[[x$id]]$bloques
  expect_equal(vapply(b, `[[`, "", "v"), vars3)
  expect_equal(vapply(b, `[[`, "", "t"), x$nombres)
  expect_null(names(b))
})

test_that("las exportaciones enseñan solo las variables de cada elemento", {
  dir <- withr::local_tempdir()
  x <- conjunta(dir)
  doc <- doc_con(dir, x$id, list("internet", "genero"))
  f <- file.path(dir, "doc.html")
  export_html(dir, doc, f)
  html <- leer_texto(f)
  pags <- strsplit(html, "<section", fixed = TRUE)[[1]][-1]
  esc <- htmltools::htmlEscape(x$nombres)
  expect_true(grepl(esc[1], pags[1], fixed = TRUE))
  expect_false(grepl(esc[2], pags[1], fixed = TRUE))
  expect_true(grepl(esc[2], pags[2], fixed = TRUE))
  expect_false(grepl(esc[3], html, fixed = TRUE))

  # «solo las tablas»: el resultado sale una vez, con lo que enseñan sus elementos
  t <- doc_tables(dir, doc)
  expect_length(t, 1)
  expect_equal(attr(t[[1]]$table, "bloques"), c("internet", "genero"))
  expect_equal(t[[1]]$title, "Resumen de 2 variables")
  entero <- doc_tables(dir, doc_con(dir, x$id, list("internet", character())))
  expect_equal(attr(entero[[1]]$table, "bloques"), vars3)

  docx <- file.path(dir, "doc.docx")
  export_docx(dir, doc, docx)
  texto <- paste(officer::docx_summary(officer::read_docx(docx))$text, collapse = " ")
  expect_true(all(vapply(x$nombres[1:2], grepl, TRUE, texto, fixed = TRUE)))
  expect_false(grepl(x$nombres[3], texto, fixed = TRUE))

  pptx <- file.path(dir, "doc.pptx")
  export_pptx(dir, doc, pptx)
  s <- suppressWarnings(officer::pptx_summary(officer::read_pptx(pptx)))     # officer avisa al leer algunas medidas
  expect_true(x$nombres[1] %in% s$text[s$slide_id == 1])
  expect_false(x$nombres[2] %in% s$text[s$slide_id == 1])
  expect_false(x$nombres[3] %in% s$text)
})

test_that("un elemento cuyas variables ya no están no rompe la exportación", {
  dir <- withr::local_tempdir()
  x <- conjunta(dir)
  doc <- doc_con(dir, x$id, list("no_existe"))
  expect_no_error(export_html(dir, doc, file.path(dir, "a.html")))
  expect_no_error(export_pptx(dir, doc, file.path(dir, "a.pptx")))
  expect_no_error(export_docx(dir, doc, file.path(dir, "a.docx")))
  expect_length(doc_tables(dir, doc), 0)
})

test_that("el reparto en páginas se calcula con las variables del elemento", {
  dir <- withr::local_tempdir()
  x <- conjunta(dir, c("internet", "redes_sociales", "prensa", "tv", "satisfaccion", "region", "habitat", "genero"))
  entera <- paginar_documento(dir, doc_con(dir, x$id, list(character())), "html")
  una <- paginar_documento(dir, doc_con(dir, x$id, list("genero")), "html")
  expect_gt(length(entera$pages), 1)
  expect_length(una$pages, 1)
})
