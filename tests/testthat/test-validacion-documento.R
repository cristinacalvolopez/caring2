# Validación del documento de Informes: el JSON lo manda el cliente (o viene en un .caring) y
# acaba en el HTML exportado. Fase 0 del informe de revisión (hallazgo 1).

# Un documento con valores hostiles en todos los campos que acaban en el HTML.
doc_hostil <- function(ref_tabla, ref_grafico) {
  d <- new_document("Prueba", "slides")
  d$title <- '</title><script>boom("titulo")</script>'
  d$theme <- 'x" onmouseover="alert(\'tema\')'
  p <- d$pages[[1]]
  p$bg <- 'red" onmouseover="alert(\'fondo\')'
  p$elements <- list(
    list(id = 'a" onclick="alert(\'id\')', kind = "text", x = "0px;background:url(javascript:alert('x'))", y = 10, w = 100, h = 50,
         text = "<b>no se usa: hay runs</b>",
         runs = list(list(t = "<img src=x onerror=boom('texto')>", m = 'red" onmouseover="alert(\'marca\')')),
         style = list(color = 'red" onmouseover="alert(\'color\')', bg = 'red;}</style><script>alert(\'bg\')</script>',
                      align = 'left" onmouseover="alert(\'align\')', size = '18px" onmouseover="alert(\'size\')')),
    list(id = "b1", kind = "shape", x = 0, y = 0, w = 10, h = 10,
         style = list(bg = 'x" onmouseover="alert(\'forma\')', shape = 'x" onmouseover="alert(\'shape\')', radius = "5px;alert('r')")),
    list(id = "c1", kind = "result", ref = ref_tabla, x = 0, y = 0, w = 100, h = 100,
         style = list(palette = 'netcoin" onmouseover="alert(\'paleta\')', bg = 'x" onmouseover="alert(\'rbg\')', radius = "9px;alert('rr')")),
    list(id = "c2", kind = "result", ref = ref_grafico, x = 0, y = 0, w = 100, h = 100,
         style = list(palette = 'netcoin" onmouseover="alert(\'paleta2\')')),
    list(id = "d1", kind = 'x" onmouseover="alert(\'kind\')', x = 0, y = 0, w = 1, h = 1),
    list(id = "e1", kind = "image", src = '../../x" onerror="alert(\'src\')', x = 0, y = 0, w = 1, h = 1))
  d$pages[[1]] <- p
  d
}

proyecto_con_resultados <- function(dir = withr::local_tempdir(.local_envir = parent.frame())) {
  dir.create(file.path(dir, "resultados"), showWarnings = FALSE)
  tab <- save_result(dir, "tabla", "Tabla", list(table = data.frame(Variable = "a", n = 1)), data_hash = recipe_hash(list()))
  gra <- save_result(dir, "grafico", "Gráfico", list(fig = '{"data":[],"layout":{}}', figs = list()), data_hash = recipe_hash(list()))
  list(dir = dir, tabla = tab, grafico = gra)
}

# Los valores hostiles de estilo no pueden acabar como atributos ni etiquetas. El texto y el título sí se
# conservan (son datos), pero escapados: sus cargas usan `boom()` para distinguirlas de las de los estilos.
# Plotly (modo presentar) va entero dentro del HTML y contiene, legítimamente, cadenas como «onclick» o «alert(»:
# se quitan los <script> largos antes de buscar.
sin_librerias <- function(html) {
  partes <- strsplit(html, "<script>", fixed = TRUE)[[1]]
  grande <- c(FALSE, nchar(partes[-1]) > 50000)
  partes[grande] <- sub("^.*?</script>", "", partes[grande])
  paste(partes, collapse = "<script>")
}

sin_inyeccion <- function(html) {
  html <- sin_librerias(html)
  expect_false(grepl("onmouseover|onclick", html, ignore.case = TRUE))
  expect_false(grepl("<img src=x", html, fixed = TRUE))
  expect_false(grepl("<script>boom", html, fixed = TRUE))
  expect_true(grepl("&lt;img src=x onerror=boom", html, fixed = TRUE))   # el texto sí está, escapado
  expect_false(grepl("alert(", html, fixed = TRUE))
  expect_false(grepl("javascript:", html, fixed = TRUE))
  expect_false(grepl("<script>alert", html, fixed = TRUE))
  expect_false(grepl("</title><script", html, fixed = TRUE))
}

test_that("exportar un documento con valores hostiles no inyecta HTML (en cada modo)", {
  pr <- proyecto_con_resultados()
  doc <- doc_hostil(pr$tabla, pr$grafico)
  for (modo in list(list(), list(present = TRUE), list(static = TRUE))) {
    f <- withr::local_tempfile(fileext = ".html")
    do.call(export_html, c(list(pr$dir, doc, f), modo))
    sin_inyeccion(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
  }
})

test_that("clean_document sustituye lo no válido y descarta lo desconocido", {
  d <- clean_document(doc_hostil("abc", "def"))
  expect_null(d$theme)                                    # estilo desconocido
  expect_null(d$pages[[1]]$bg)
  els <- d$pages[[1]]$elements
  expect_length(els, 5)                                   # el elemento de tipo no válido se descarta
  t <- els[[1]]
  expect_match(t$id, "^[a-f0-9]+$")                       # id regenerado
  expect_equal(t$x, 0)                                    # número inválido → 0
  expect_equal(t$y, 10)
  expect_null(t$style$color); expect_null(t$style$bg); expect_null(t$style$align); expect_null(t$style$size)
  expect_null(t$runs[[1]]$m)
  expect_equal(t$runs[[1]]$t, "<img src=x onerror=boom('texto')>")              # el texto se conserva (se escapa al exportar)
  expect_null(els[[2]]$style$shape); expect_null(els[[2]]$style$radius)
  expect_null(els[[3]]$style$palette)
  expect_null(els[[5]]$src)
  # valores válidos pasan tal cual
  ok <- list(id = "abc123", title = "T", type = "report", pages = list(list(id = "p1", bg = "#FFFFFF", elements = list(
    list(id = "e1", kind = "text", x = -5.5, y = 1, w = 20, h = 30, text = "hola",
         style = list(size = 24, bold = TRUE, color = "#12ab34", align = "center", bg = "transparent", palette = "netcoin"))))))
  e <- clean_document(ok)$pages[[1]]$elements[[1]]
  expect_equal(e$x, -5.5)
  expect_equal(e$style, list(size = 24, bold = TRUE, color = "#12ab34", align = "center", bg = "transparent", palette = "netcoin"))
  expect_error(clean_document(list(id = "../x", type = "slides", pages = list())), "no válido")
  expect_error(clean_document(list(id = "ab", type = "otro", pages = list())), "no válido")
  expect_error(clean_document("no soy un documento"), "no válido")
})

# Quita los campos vacíos y ordena los nombres, para comparar documentos sin que importe el orden.
normaliza <- function(x) {
  if (!is.list(x)) return(x)
  x <- x[!vapply(x, is.null, logical(1))]
  if (!is.null(names(x))) x <- x[order(names(x))]
  lapply(x, normaliza)
}

test_that("la validación no cambia los documentos legítimos (todos los estilos y tipos)", {
  for (tipo in c("slides", "report")) for (th in names(caring_themes)) {
    d <- apply_theme(new_document("Título", tipo), th)
    d$pages <- c(d$pages, list(page_template("blanca", tipo, theme = th)))
    ida_y_vuelta <- jsonlite::fromJSON(jsonlite::toJSON(d, auto_unbox = TRUE, null = "null", digits = NA), simplifyVector = FALSE)
    expect_equal(normaliza(clean_document(ida_y_vuelta)), normaliza(ida_y_vuelta),
                 info = paste(tipo, th))
  }
})

test_that("el editor no puede guardar un documento hostil, y un documento viejo se limpia al leerlo", {
  con <- local_storage()
  u <- get_user(con, create_user(con, "a@ejemplo.com", "Ana", "contraseña-segura")$id)
  p <- create_project(con, u, demo_sav(), "demo.sav")
  pr <- proyecto_con_resultados(project_path(con, p$id))
  doc <- new_document("Original", "slides"); save_document(pr$dir, doc)
  hostil <- doc_hostil(pr$tabla, pr$grafico); hostil$id <- doc$id
  probar_informes(pr$dir, doc, TRUE, con = con, id = p$id, function(session) {
    session$setInputs(doc_json = as.character(jsonlite::toJSON(hostil, auto_unbox = TRUE, null = "null")))
  })
  guardado <- paste(readLines(file.path(pr$dir, "informes", paste0(doc$id, ".json")), warn = FALSE, encoding = "UTF-8"), collapse = "")
  expect_false(grepl("onmouseover|onclick|alert\\(|javascript:", guardado))
  # un archivo ya en disco (p. ej. importado en un .caring) se limpia al cargarlo y al exportarlo
  f <- file.path(pr$dir, "informes", paste0(doc$id, ".json"))
  jsonlite::write_json(hostil, f, auto_unbox = TRUE, null = "null")
  expect_false(grepl("onmouseover|alert\\(", paste(unlist(load_document(pr$dir, doc$id)), collapse = " ")))
  out <- withr::local_tempfile(fileext = ".html")
  export_html(pr$dir, jsonlite::read_json(f, simplifyVector = FALSE), out)
  sin_inyeccion(paste(readLines(out, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
})
