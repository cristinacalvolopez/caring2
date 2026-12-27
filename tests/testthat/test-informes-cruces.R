
# Cruces en informes: se guardan con todas las variables de columna y cada elemento enseña las que se elijan.

vf <- c("internet", "satisfaccion", "region")          # filas
vc <- c("genero", "habitat", "prensa")                 # columnas; al añadirlo se veían las dos primeras

# Un proyecto de prueba con un cruce guardado como lo deja Tablas.
cruce <- function(dir, filas = vf, columnas = vc, vistas = vc[1:2], control = NULL) {
  d <- read_any(demo_sav())
  sp <- list(mode = if (is.null(control)) "two" else "three", v1 = filas[1], v2 = columnas[1], v3 = control,
             filas = filas, columnas = columnas, cols = vistas, completa = TRUE, estadistico = "pct_col")
  x <- explore_from_spec(d, sp)
  tab <- cruces_completa(x, sp)
  id <- save_result(dir, "tabla", x$title, list(table = tab, subtitle = x$subtitle, stats = x$stats, spec = sp),
                    data_hash = "antes")
  list(id = id, d = d, x = x, tab = tab, r = load_result(dir, id),
       nombres = tab[[1]][attr(tab, "cabeceras")])
}

doc_de <- function(dir, id, elementos, tipo = "slides") {
  dir.create(file.path(dir, "informes"), showWarnings = FALSE)
  doc <- new_document("Cruces", tipo)
  doc$pages <- lapply(elementos, function(sel) {
    p <- page_template("contenido", tipo)
    p$elements <- list(c(el("result", 48, 120, 864, 380, ref = id), sel))
    p
  })
  doc
}

columnas_de <- function(tab) unique(attr(tab, "col_vars")[nzchar(attr(tab, "col_vars"))])

test_that("la tabla amplia sabe qué variable es cada fila y cada columna, y se guarda con todas", {
  dir <- withr::local_tempdir()
  x <- cruce(dir)
  expect_equal(columnas_de(x$x$table), vc[1:2])                    # en pantalla, las que se veían
  expect_equal(columnas_de(x$tab), vc)                             # guardada, todas
  expect_length(attr(x$tab, "col_vars"), ncol(x$tab))
  expect_equal(attr(x$tab, "bloques"), vf)
  # con variable de control, cada variable de columna sale en todas sus categorías
  t3 <- cruces_tabla(explore_cruces(x$d, "satisfaccion", c("genero", "prensa"), control = "habitat")$cubo)
  expect_length(attr(t3, "col_vars"), ncol(t3))
  expect_equal(as.integer(table(attr(t3, "col_vars"))[c("genero", "prensa")]), c(6L, 6L))
  # las numéricas solo salen en los % verticales y las frecuencias: en los horizontales no dejan bloque
  cubo <- explore_cruces(x$d, c("edad", "internet"), "genero")$cubo
  expect_equal(attr(cruces_tabla(cubo, "pct_col"), "bloques"), c("edad", "internet"))
  expect_equal(attr(cruces_tabla(cubo, "pct_row"), "bloques"), "internet")
})

test_that("un elemento enseña las filas y columnas elegidas, con la fila de casos", {
  dir <- withr::local_tempdir()
  x <- cruce(dir)
  t <- tabla_elemento(x$r, list(vars = list("satisfaccion"), cols = list("habitat")))
  expect_equal(columnas_de(t), "habitat")
  expect_equal(attr(t, "bloques"), "satisfaccion")
  expect_equal(t[[1]][1], "Casos")
  expect_equal(t[[1]][attr(t, "cabeceras")], x$nombres[2])
  expect_equal(names(t)[1:2], c("Categoría", "Total"))
  expect_equal(attr(t, "cab_superior")$texto, c("", "Tamaño de hábitat"))
  expect_equal(max(attr(t, "cab_superior")$hasta), ncol(t))
  expect_identical(tabla_elemento(x$r, list()), x$r$object$table)
  expect_null(tabla_elemento(x$r, list(cols = list("no_existe"))))
  expect_null(tabla_elemento(x$r, list(vars = list("no_existe"))))
  # el título cuenta lo que se enseña
  expect_equal(titulo_elemento(x$r, t)$title, "Cruce de 1 variable en filas por 1 variable en columnas")
  expect_equal(titulo_elemento(x$r, x$r$object$table)$title, x$r$title)
})

test_that("un cruce guardado antes toma las variables de su receta", {
  dir <- withr::local_tempdir()
  x <- cruce(dir)
  x$r$object$table <- x$x$table                                    # solo con las columnas que se veían
  attr(x$r$object$table, "bloques") <- attr(x$r$object$table, "col_vars") <- NULL
  tab <- tabla_con_bloques(x$r$object)
  expect_equal(attr(tab, "bloques"), vf)
  expect_equal(attr(tab, "col_vars"), attr(x$x$table, "col_vars"))
  expect_equal(columnas_de(tabla_elemento(x$r, list(cols = list("genero")))), "genero")
  # y su título deja de prometer columnas que no lleva
  expect_match(titulo_elemento(x$r, tab)$title, "por 2 variables en columnas")
})

test_that("una variable que no cabe en una página se reparte en partes que la completan", {
  dir <- withr::local_tempdir()
  x <- cruce(dir)
  entera <- tabla_elemento(x$r, list(vars = list("satisfaccion")))
  partes <- lapply(1:3, function(i) tabla_elemento(x$r, list(vars = list("satisfaccion"), trozo = list(i, 3))))
  cuerpo <- function(t) t[[1]][seq(attr(t, "cabeceras") + 1, nrow(t))]
  expect_equal(unlist(lapply(partes, cuerpo)), cuerpo(entera))
  expect_equal(vapply(partes, function(t) t[[1]][1], ""), rep("Casos", 3))
  expect_equal(partes[[2]][[1]][attr(partes[[2]], "cabeceras")], paste(x$nombres[2], "(cont.)"))
  expect_equal(partes[[1]][[1]][attr(partes[[1]], "cabeceras")], x$nombres[2])
})

test_that("las columnas y la parte de cada elemento se guardan, y lo que no vale se descarta", {
  dir <- withr::local_tempdir()
  x <- cruce(dir)
  doc <- doc_de(dir, x$id, list(list(cols = list("genero"), trozo = list(2, 2))))
  save_document(dir, doc)
  e <- load_document(dir, doc$id)$pages[[1]]$elements[[1]]
  expect_equal(e$cols, list("genero"))
  expect_equal(unlist(e$trozo), c(2, 2))
  expect_match(paste(readLines(doc_path(dir, doc$id), warn = FALSE), collapse = ""), '"cols":["genero"]', fixed = TRUE)
  for (malo in list(list(3, 2), list(0, 1), list(1), list("1", "2"), list(1, 1000), list(1.5, 2))) {
    expect_null(v_trozo(malo))
  }
})

test_that("el editor recibe las columnas, las que se veían y las variables de filas", {
  dir <- withr::local_tempdir()
  x <- cruce(dir)
  a <- editor_assets(dir, list_results(dir))$results[[x$id]]
  expect_equal(vapply(a$columnas, `[[`, "", "v"), vc)
  expect_equal(vapply(a$columnas, `[[`, "", "t"), c("Género", "Tamaño de hábitat", "Lee prensa"))
  # las casillas de cada una en el HTML, contadas desde 0: antes van la etiqueta y el total, y cada una de las dos
  # categorías de género ocupa dos (la cifra y sus asteriscos)
  expect_equal(unlist(a$columnas[[1]]$i), 2:5)
  expect_equal(unlist(a$visibles), vc[1:2])
  expect_equal(vapply(a$bloques, `[[`, "", "v"), vf)
  expect_true(a$leyenda)
  # con una sola variable a cada lado también hay filas y columnas
  uno <- cruce(dir, "satisfaccion", "genero", "genero", control = "habitat")
  b <- editor_assets(dir, list_results(dir))$results[[uno$id]]
  expect_length(b$bloques, 1)
  expect_length(b$columnas, 1)
})

test_that("las exportaciones enseñan solo lo elegido en cada elemento", {
  dir <- withr::local_tempdir()
  x <- cruce(dir)
  doc <- doc_de(dir, x$id, list(list(vars = list("internet"), cols = list("genero")),
                                list(vars = list("region"), cols = list("habitat"))))
  f <- file.path(dir, "doc.html")
  export_html(dir, doc, f)
  pags <- strsplit(leer_texto(f), "<section", fixed = TRUE)[[1]][-1]
  esc <- htmltools::htmlEscape
  expect_true(grepl(esc("Género"), pags[1], fixed = TRUE))
  expect_false(grepl(esc("Tamaño de hábitat"), pags[1], fixed = TRUE))
  expect_true(grepl(esc("Tamaño de hábitat"), pags[2], fixed = TRUE))
  expect_false(grepl("Lee prensa", paste(pags, collapse = ""), fixed = TRUE))

  t <- doc_tables(dir, doc)                                        # una sola vez, con lo que enseñan sus elementos
  expect_length(t, 1)
  expect_equal(columnas_de(t[[1]]$table), c("genero", "habitat"))
  expect_equal(attr(t[[1]]$table, "bloques"), c("internet", "region"))
  expect_match(t[[1]]$title, "Cruce de 2 variables en filas por 2 variables en columnas")
  expect_no_error(export_tables_xlsx(dir, doc, file.path(dir, "t.xlsx")))

  pptx <- file.path(dir, "doc.pptx")
  export_pptx(dir, doc, pptx)
  s <- suppressWarnings(officer::pptx_summary(officer::read_pptx(pptx)))
  expect_true("Género" %in% s$text[s$slide_id == 1])
  expect_false("Lee prensa" %in% s$text)
  expect_no_error(export_docx(dir, doc, file.path(dir, "doc.docx")))
})

test_that("al cambiar los datos el cruce se rehace con todas sus columnas", {
  dir <- withr::local_tempdir()
  x <- cruce(dir)
  suppressWarnings(refresh_results(dir, x$d, "despues"))
  r <- load_result(dir, x$id)
  expect_equal(r$data_hash, "despues")
  expect_equal(columnas_de(r$object$table), vc)
})

test_that("el título de una página cuenta sus variables tanto si se guardó en español como en inglés", {
  dir <- withr::local_tempdir()
  x <- cruce(dir)
  t <- tabla_elemento(x$r, list(vars = list("satisfaccion"), cols = list("habitat")))
  en <- x$r
  en$title <- "Crosstab of 3 variables in rows by 3 variables in columns"
  for (idioma in c("es", "en")) withr::with_options(list(caring2.idioma = idioma), {    # el de quien lo mira no cambia nada
    expect_equal(titulo_elemento(x$r, t)$title, "Cruce de 1 variable en filas por 1 variable en columnas")
    expect_equal(titulo_elemento(en, t)$title, "Crosstab of 1 variable in rows by 1 variable in columns")
  })
})
