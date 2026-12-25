
# Reparto de tablas grandes al exportar (R/paginar.R).

amplia <- list(mode = "two", v1 = "internet", v2 = "genero",
               filas = c("internet", "redes_sociales", "prensa", "tv", "satisfaccion", "region", "habitat", "edad"),
               columnas = c("genero", "educacion"))
tres <- list(mode = "three", v1 = "satisfaccion", v2 = "educacion", v3 = "genero",
             filas = c("satisfaccion", "internet"), columnas = "region")
pequena <- list(mode = "one", v1 = "genero")

# Un documento con una tabla por página; devuelve list(doc, tablas).
documento <- function(dir, specs, tipo = "slides", caja = list(x = 30, y = 60, w = 900, h = 440), tema = "clasico") {
  dir.create(file.path(dir, "resultados"), showWarnings = FALSE)
  dir.create(file.path(dir, "informes"), showWarnings = FALSE)
  d <- read_any(demo_sav())
  tablas <- lapply(specs, function(sp) explore_from_spec(d, sp))
  doc <- new_document("Tablas grandes", tipo, tema)
  doc$pages <- c(doc$pages[1], lapply(tablas, function(r) {
    id <- save_result(dir, "tabla", r$title, list(table = r$table, subtitle = r$subtitle, stats = r$stats))
    p <- page_template("contenido", tipo, theme = tema)
    p$elements <- c(Filter(function(e) identical(e$role, "title") || identical(e$role, "heading"), p$elements),
                    list(el("result", caja$x, caja$y, caja$w, caja$h, ref = id)))
    p
  }))
  list(doc = doc, tablas = lapply(tablas, `[[`, "table"))
}

resultados_de <- function(paginas) unlist(lapply(paginas, function(p) Filter(function(e) e$kind == "result", p$elements)), recursive = FALSE)

xml_de <- function(zip, fichero) {
  tmp <- withr::local_tempdir()
  utils::unzip(zip, fichero, exdir = tmp)
  paste(readLines(file.path(tmp, fichero), warn = FALSE, encoding = "UTF-8"), collapse = "")
}

test_that("un trozo de tabla conserva nombres, cabeceras y marcas", {
  t <- explore_from_spec(read_any(demo_sav()), tres)$table
  ctl <- attr(t, "cab_control")
  cols <- c(1L, ctl$desde[2]:ctl$hasta[2])                      # solo el segundo bloque del control
  filas <- c(1L, attr(t, "cabeceras")[2] + 0:2)
  p <- tabla_parte(t, filas, cols)
  expect_equal(names(p), names(t)[cols])
  expect_equal(attr(p, "cab_control")$texto, ctl$texto[2])
  expect_equal(c(attr(p, "cab_control")$desde, attr(p, "cab_control")$hasta), c(2L, length(cols)))
  expect_equal(range(c(attr(p, "cab_superior")$desde, attr(p, "cab_superior")$hasta)), c(2L, length(cols)))
  expect_equal(attr(p, "cabeceras"), 2L)
  expect_equal(attr(p, "roles"), attr(t, "roles")[filas])
  if (!is.null(attr(t, "sig_celdas"))) expect_equal(attr(p, "sig_celdas"), attr(t, "sig_celdas")[filas, cols, drop = FALSE])
})

test_that("las filas se reparten sin partir variables ni separar la prueba", {
  #        casos | cab a b chi sig v | cab a b chi sig v | cab a b chi sig v
  roles <- c("base", rep(c("cab", "dato", "dato", "chi", "sig", "v"), 3))
  cab <- which(roles == "cab")
  p <- repartir_filas(rep(10, length(roles)), cab, roles, cabe1 = 140, cabe = 140)
  expect_length(p, 2)
  expect_equal(p[[1]], 1:13)                                     # dos variables enteras
  expect_equal(p[[2]], c(1L, 14:19))                             # la fila de casos se repite
  # un bloque que no cabe en una página repite su encabezado y la prueba va con la última fila de datos
  p <- repartir_filas(rep(10, 7), 2L, roles[1:7], cabe1 = 60, cabe = 60)
  expect_true(all(2L %in% p[[1]], 2L %in% p[[2]]))
  expect_true(all(4:7 %in% p[[length(p)]]))
  expect_equal(sort(unique(unlist(p))), 1:7)
  # sin bloques (una frecuencia larga), fila a fila
  p <- repartir_filas(rep(10, 25), cabe1 = 100, cabe = 100)
  expect_equal(unlist(p), 1:25)
  expect_length(p, 3)
})

test_that("las columnas se reparten por variables y las etiquetas se repiten", {
  t <- explore_from_spec(read_any(demo_sav()), amplia)$table
  sup <- attr(t, "cab_superior")
  partes <- repartir_columnas(t, rep(50, ncol(t)), 350)
  expect_length(partes, 2)
  expect_true(all(vapply(partes, function(x) 1L %in% x, TRUE)))
  for (k in which(nzchar(sup$texto))) {                          # cada variable entera en una parte
    expect_true(any(vapply(partes, function(x) all(sup$desde[k]:sup$hasta[k] %in% x), TRUE)))
  }
  expect_equal(sort(unique(unlist(partes))), seq_along(t))
})

test_that("una tabla larga pasa a páginas de continuación y una pequeña no cambia", {
  dir <- withr::local_tempdir()
  x <- documento(dir, list(amplia, pequena))
  p <- paginar_documento(dir, clean_document(x$doc), "pptx")$pages
  expect_gt(length(p), 3)
  res <- resultados_de(p)
  largas <- res[-length(res)]
  expect_equal(sort(unique(unlist(lapply(largas, function(e) e$parte$filas)))), seq_len(nrow(x$tablas[[1]])))
  expect_true(all(vapply(res, function(e) e$y + e$h <= 540 && e$x + e$w <= 960, TRUE)))
  titulo <- Filter(function(e) identical(e$role, "title"), p[[3]]$elements)
  expect_match(titulo[[1]]$text, "(cont.)", fixed = TRUE)
  chica <- res[[length(res)]]
  expect_null(chica$parte$letra)                                 # se dibuja como siempre
  expect_equal(c(chica$x, chica$y, chica$w, chica$h), c(30, 60, 900, 440))
})

test_that("PowerPoint: una diapositiva por parte, fondos con geometría y la misma letra en toda la tabla", {
  dir <- withr::local_tempdir()
  x <- documento(dir, list(amplia))
  f <- tempfile(fileext = ".pptx"); export_pptx(dir, x$doc, f)
  n <- length(paginar_documento(dir, clean_document(x$doc), "pptx")$pages)
  expect_equal(length(officer::read_pptx(f)), n)
  portada <- xml_de(f, "ppt/slides/slide1.xml")
  expect_match(portada, "prstGeom prst=\"rect\"")
  expect_no_match(portada, "</a:xfrm>\\s*<a:solidFill>")           # sin geometría, PowerPoint no pinta el fondo
  diap <- xml_de(f, "ppt/slides/slide2.xml")
  tabla <- regmatches(diap, regexpr("<a:tbl>.*</a:tbl>", diap))
  expect_true(grepl("*", tabla, fixed = TRUE))
  expect_length(unique(regmatches(tabla, gregexpr(" sz=\"[0-9]+\"", tabla))[[1]]), 1)
  expect_match(diap, "la casilla difiere")
})

test_that("HTML: las tablas repartidas, con su leyenda", {
  dir <- withr::local_tempdir()
  x <- documento(dir, list(amplia), "report", list(x = 40, y = 60, w = 515, h = 300))
  f <- tempfile(fileext = ".html"); export_html(dir, x$doc, f)
  h <- leer_texto(f)
  n <- length(paginar_documento(dir, clean_document(x$doc), "html")$pages)
  expect_gt(n, 2)
  expect_equal(length(gregexpr("<section class=\"page\"", h)[[1]]), n)
  expect_match(h, "class=\"tbl fit\"", fixed = TRUE)
  expect_match(h, "class=\"ley\"", fixed = TRUE)
})

test_that("Word: apaisado solo para las tablas que no caben", {
  dir <- withr::local_tempdir()
  x <- documento(dir, list(tres), "report")
  f <- tempfile(fileext = ".docx"); export_docx(dir, x$doc, f)
  expect_match(xml_de(f, "word/document.xml"), "w:orient=\"landscape\"")
  export_tables_docx(dir, x$doc, f)
  expect_match(xml_de(f, "word/document.xml"), "w:orient=\"landscape\"")
  dir2 <- withr::local_tempdir(); y <- documento(dir2, list(pequena), "report")
  export_docx(dir2, y$doc, f)
  expect_no_match(xml_de(f, "word/document.xml"), "w:orient=\"landscape\"")
})

test_that("Excel: la tabla amplia lleva los nombres de las variables en la cabecera", {
  dir <- withr::local_tempdir()
  x <- documento(dir, list(amplia, pequena))
  f <- tempfile(fileext = ".xlsx"); export_tables_xlsx(dir, x$doc, f)
  cab <- openxlsx::read.xlsx(f, sheet = 1, rows = 4:5, colNames = FALSE, skipEmptyCols = FALSE)
  expect_true(all(c("Género", "Nivel educativo") %in% unlist(cab[1, ])))
  expect_true(all(c("Mujer", "Sin estudios") %in% unlist(cab[2, ])))
  d1 <- openxlsx::read.xlsx(f, sheet = 1, startRow = 6, colNames = FALSE)
  expect_equal(d1[1, 1], x$tablas[[1]][1, 1])
  d2 <- openxlsx::read.xlsx(f, sheet = 2, startRow = 4)          # las demás, como antes: una fila de cabecera
  expect_equal(d2[[1]][1], x$tablas[[2]][1, 1])
})
