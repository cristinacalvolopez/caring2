# Idiomas: cada texto de t_() tiene su traducción en inst/app/i18n/en.csv (ver R/i18n.R).

textos_t <- function() {
  fs <- list.files(testthat::test_path("..", "..", "R"), "\\.R$", full.names = TRUE)
  x <- unlist(lapply(fs, function(f) {
    l <- readLines(f, warn = FALSE, encoding = "UTF-8")
    l <- paste(l[!grepl("^\\s*#", l)], collapse = "\n")                    # sin los comentarios
    m <- regmatches(l, gregexpr('\\bt_\\("((?:[^"\\\\]|\\\\.)*)"', l, perl = TRUE))[[1]]
    vapply(sub("^t_\\(", "", m), function(s) eval(parse(text = s, encoding = "UTF-8")), "")  # como lo lee R: \n, \" …
  }))
  unique(x)
}

test_that("todos los textos de t_() están traducidos al inglés, con las mismas partes variables", {
  skip_if_not(dir.exists(testthat::test_path("..", "..", "R")))
  d <- utils::read.csv(app_file("i18n", "en.csv"), encoding = "UTF-8", colClasses = "character")
  expect_false(anyDuplicated(d$es) > 0)
  faltan <- setdiff(textos_t(), d$es)
  expect_equal(length(faltan), 0, info = paste("Sin traducir:", paste(faltan, collapse = " | ")))
  huecos <- function(x) lengths(regmatches(x, gregexpr("%[sdf]", x)))
  distintos <- d$es[huecos(d$es) != huecos(d$en)]
  expect_equal(length(distintos), 0, info = paste("Partes variables distintas:", paste(distintos, collapse = " | ")))
  expect_true(all(nzchar(d$en)))
})

test_that("los textos de t_() de JavaScript (www/caring.js y www/editor.js) también están traducidos", {
  d <- utils::read.csv(app_file("i18n", "en.csv"), encoding = "UTF-8", colClasses = "character")
  x <- unlist(lapply(c("caring.js", "editor.js"), function(f) {
    l <- paste(readLines(app_file("www", f), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    l <- gsub("(^|\n)\\s*//[^\n]*", "\\1", l)                                  # sin los comentarios
    # t_("…") y t_(a ? "…" : "…")
    m <- regmatches(l, gregexpr('\\bt_\\(([^()"]*\\?\\s*)?"(?:[^"\\\\]|\\\\.)*"(\\s*:\\s*"(?:[^"\\\\]|\\\\.)*")?', l, perl = TRUE))[[1]]
    unlist(lapply(regmatches(m, gregexpr('"(?:[^"\\\\]|\\\\.)*"', m, perl = TRUE)), function(s) vapply(s, jsonlite::fromJSON, "")))
  }))
  faltan <- setdiff(unique(x), c(d$es, "texto en español"))
  expect_equal(length(faltan), 0, info = paste("Sin traducir:", paste(faltan, collapse = " | ")))
  withr::with_options(list(caring2.idioma = "en"), expect_match(as.character(script_idioma("en")), "Saved", fixed = TRUE))
  expect_null(script_idioma("es"))
})

test_that("t_() traduce según el idioma y deja el español como está", {
  expect_equal(t_("Iniciar sesión"), "Iniciar sesión")
  withr::with_options(list(caring2.idioma = "en"), {
    expect_equal(t_("Iniciar sesión"), "Sign in")
    expect_equal(t_("He leído la %s", "x"), "I have read the x")
    expect_equal(t_("Texto que no está"), "Texto que no está")     # sin traducción, el original
    expect_equal(fmt_num(1234.5, 1), "1,234.5")
  })
  expect_equal(fmt_num(1234.5, 1), "1234,5")
})

test_that("en inglés los avisos propios no salen como errores de R", {
  skip_if_not(dir.exists(testthat::test_path("..", "..", "R")))
  fs <- list.files(testthat::test_path("..", "..", "R"), "\\.R$", full.names = TRUE)
  l <- paste(unlist(lapply(fs, readLines, warn = FALSE, encoding = "UTF-8")), collapse = "\n")
  m <- regmatches(l, gregexpr('\\bstop\\(t_\\("(?:[^"\\\\]|\\\\.)*"', l, perl = TRUE))[[1]]
  avisos <- unique(vapply(sub("^stop\\(t_\\(", "", m), function(s) eval(parse(text = s, encoding = "UTF-8")), ""))
  expect_gt(length(avisos), 100)
  withr::with_options(list(caring2.idioma = "en"), {
    # todos, con una etiqueta en inglés en las partes variables
    x <- gsub("%[sd]", "Level of studies of the father", t_(avisos))
    x <- trimws(gsub("%%", "%", x, fixed = TRUE))
    salen <- vapply(x, function(a) error_es(simpleError(a)), "", USE.NAMES = FALSE)
    expect_equal(salen, x)
    lista <- paste0(t_("Estas variables no son categóricas: "), "age, weight of the case")
    expect_equal(error_es(simpleError(lista)), lista)
    # los de R siguen explicándose
    expect_match(error_es(simpleError("subscript out of bounds")), "does not exist")
    expect_match(error_es("Some unknown failure with the thing"), "^The operation could not be completed")
  })
})

test_that("el idioma de una petición: cookie, si no navegador, si no español", {
  expect_equal(idioma_peticion(list(HTTP_COOKIE = "a=1; caring_lang=en", HTTP_ACCEPT_LANGUAGE = "es-ES")), "en")
  expect_equal(idioma_peticion(list(HTTP_ACCEPT_LANGUAGE = "fr-FR,en-GB;q=0.8,es;q=0.5")), "en")
  expect_equal(idioma_peticion(list(HTTP_ACCEPT_LANGUAGE = "fr-FR")), "es")
  expect_equal(idioma_peticion(list()), "es")
})

test_that("en inglés salen traducidas las cabeceras de las tablas, en pantalla y al exportar", {
  d <- read_any(ext_file("demo_encuesta.sav"))
  withr::with_options(list(caring2.idioma = "en"), {
    tab <- explore_two(d, "edad", "genero")$table
    h <- as.character(html_table(tab))
    expect_match(h, ">Mean<")
    expect_false(grepl(">Media<", h, fixed = TRUE))
    expect_true(all(c("Mean", "Median", "Std. dev.") %in% flextable_caring(tab)$col_keys))
    expect_true("Media" %in% names(tab))                      # los datos de la tabla siguen en español
  })
  expect_identical(tabla_traducida(tab), tab)
})
