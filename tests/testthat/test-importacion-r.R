# Un .caring es un archivo de fuera: no puede llevar datos en formato R (readRDS()/load() ejecutan lo
# que lleve el archivo) y sus documentos se reconstruyen con valores válidos.
# Hallazgos 5 (parte de los .caring) y 7 del informe de revisión.

usuario_a <- function(con) get_user(con, create_user(con, "a@ejemplo.com", "A", "contraseña-segura")$id)

# Un .caring mínimo y válido al que se añaden archivos (nombre → contenido).
caring_con <- function(extra = list()) {
  tmp <- withr::local_tempdir(.local_envir = parent.frame())
  writeLines(jsonlite::toJSON(list(formato = project_format, version = 1, nombre = "X", archivo = "x.sav"), auto_unbox = TRUE),
             file.path(tmp, "proyecto.json"))
  file.copy(demo_sav(), file.path(tmp, "original.sav"))
  writeLines(to_json_data(list()), file.path(tmp, "receta.json"))
  for (n in names(extra)) {
    dir.create(dirname(file.path(tmp, n)), recursive = TRUE, showWarnings = FALSE)
    writeLines(extra[[n]], file.path(tmp, n))
  }
  f <- tempfile(fileext = ".caring")
  zip::zip(f, list.files(tmp, recursive = TRUE), root = tmp)
  f
}

test_that("un .caring con datos en formato R (originales o anexos) se rechaza", {
  con <- local_storage(); a <- usuario_a(con)
  malos <- c("anexos/aaaa1111bbbb2222.rds", "anexos/aaaa1111bbbb2222.RData", "anexos/aaaa1111bbbb2222.rda", "anexos/aaaa1111bbbb2222.RDS")
  for (n in malos) {
    r <- import_project(con, a, caring_con(stats::setNames(list("no se llega a leer"), n)))
    expect_false(r$ok, info = n)
    expect_match(r$error, "formato R", info = n)
    expect_match(r$error, "no se importan", info = n)
  }
  # un original en formato R (en lugar del .sav)
  for (ext in c("rds", "rdata", "rda", "RData")) {
    tmp <- withr::local_tempdir()
    writeLines(jsonlite::toJSON(list(formato = project_format, version = 1, nombre = "X", archivo = "x"), auto_unbox = TRUE), file.path(tmp, "proyecto.json"))
    writeLines("no se llega a leer", file.path(tmp, paste0("original.", ext)))
    f <- tempfile(fileext = ".caring"); zip::zip(f, list.files(tmp), root = tmp)
    r <- import_project(con, a, f)
    expect_false(r$ok, info = ext)
    expect_match(r$error, "formato R", info = ext)
  }
  expect_equal(nrow(list_projects(con, a$id)), 0)               # no se ha creado nada
  # los formatos que no son de R siguen valiendo, también como anexo
  expect_true(import_project(con, a, caring_con())$ok)
})

test_that("un proyecto cuyos datos están en .rds se exporta con .sav y se reimporta igual", {
  withr::local_options(caring2.local = TRUE)           # proyectos con datos en .rds: solo en local
  con <- local_storage(); a <- usuario_a(con)
  d0 <- read_any(demo_sav())
  d0$ñandú <- seq_len(nrow(d0)); attr(d0$ñandú, "label") <- "Variable con ñ"
  rds <- withr::local_tempfile(fileext = ".rds"); saveRDS(d0, rds)
  r <- create_project(con, a, rds, "datos.rds"); expect_true(r$ok)
  dir <- project_path(con, r$id)
  expect_match(basename(project_original(dir)), "\\.rds$")
  # un anexo también en .rds, usado por un paso de la receta
  otro <- withr::local_tempfile(fileext = ".rds"); saveRDS(d0[1:50, ], otro)
  ann <- save_annex(con, a, dir, otro, "otro.rds"); expect_true(ann$ok)
  rec <- list(list(op = "append", file = ann$file, source = "otro.rds", origin = "origen"),
              list(op = "label", var = "ñandú", label = "Con ñ y receta"))
  write_recipe(dir, rec)
  antes <- apply_recipe(read_any(project_original(dir)), read_recipe(dir), dir)

  f <- withr::local_tempfile(fileext = ".caring")
  export_project(con, r$id, f)
  nombres <- zip::zip_list(f)$filename
  expect_false(any(grepl("\\.(rds|rdata|rda)$", nombres, ignore.case = TRUE)))
  expect_true("original.sav" %in% nombres)
  expect_true(any(grepl("^anexos/.*\\.sav$", nombres)))

  r2 <- import_project(con, a, f)
  expect_true(r2$ok, info = r2$error)
  dir2 <- project_path(con, r2$id)
  rec2 <- read_recipe(dir2)
  expect_match(rec2[[1]]$file, "\\.sav$")                         # el paso apunta al anexo convertido
  despues <- apply_recipe(read_any(project_original(dir2)), rec2, dir2)
  expect_equal(names(despues), names(antes))                     # también «ñandú»
  expect_equal(dim(despues), dim(antes))
  for (v in c("genero", "educacion", "ñandú", "origen")) expect_equal(as.character(despues[[v]]), as.character(antes[[v]]), info = v)
  expect_equal(attr(despues[["ñandú"]], "label"), "Con ñ y receta")
})

test_that("al importar, los documentos se reconstruyen y los títulos son texto", {
  con <- local_storage(); a <- usuario_a(con)
  d <- new_document("Original", "slides"); d$id <- "abc123def456"
  d$pages[[1]]$bg <- "red\" onmouseover=\"alert(1)"
  d$pages[[1]]$elements <- list(list(id = "e1", kind = "text", x = 1, y = 2, w = 3, h = 4, text = "<b>texto</b>",
                                     style = list(color = "red\" onmouseover=\"alert(2)", size = 20)))
  hostil <- as.character(jsonlite::toJSON(d, auto_unbox = TRUE, null = "null"))
  ajeno <- sub("abc123def456", "ffffffffffff", hostil, fixed = TRUE)          # el id no coincide con el nombre del archivo
  res <- list(id = "abc123", kind = "tabla", created = now_utc(), title = "Título\001 con control\nlinea", object = list(table = data.frame(a = 1)))
  r <- import_project(con, a, caring_con(list("informes/abc123def456.json" = hostil, "informes/eeeeeeeeeeee.json" = ajeno,
                                                      "resultados/abc123.json" = to_json_data(res))))
  expect_true(r$ok, info = r$error)
  dir <- project_path(con, r$id)
  expect_equal(list_documents(dir)$id, "abc123def456")                         # el que no coincide, descartado
  guardado <- paste(readLines(file.path(dir, "informes", "abc123def456.json"), warn = FALSE, encoding = "UTF-8"), collapse = "")
  expect_false(grepl("onmouseover|alert", guardado))
  doc <- load_document(dir, "abc123def456")
  expect_null(doc$pages[[1]]$bg)
  expect_equal(doc$pages[[1]]$elements[[1]]$text, "<b>texto</b>")              # el texto se conserva como texto
  expect_equal(doc$pages[[1]]$elements[[1]]$style$size, 20)
  expect_equal(list_results(dir)[[1]]$title, "Título con controllinea")          # el título es texto, sin caracteres de control
  expect_equal(clean_title("Título\001 con control\nlinea"), "Título con controllinea")
  expect_equal(clean_title(NULL), "")
  expect_equal(nchar(clean_title(strrep("x", 1000))), 300)
})
