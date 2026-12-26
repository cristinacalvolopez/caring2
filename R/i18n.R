# Idiomas ---------------------------------------------------------------------------------------------
# caring2 se escribe en español y se traduce al inglés.
#
#   - Cada texto que ve el usuario se envuelve en t_(): t_("Iniciar sesión"). El texto en español es la clave.
#   - Las traducciones están en inst/i18n/en.csv (columnas es y en), que se puede revisar con Excel.
#     tests/testthat/test-idiomas.R comprueba que todo texto de t_() tiene su traducción.
#   - Con partes variables, sprintf: t_("Le falta el %s de los valores.", fmt_pct(x)). Entonces un % literal
#     del texto se escribe %%.
#   - El idioma es el de cada sesión (session$userData$idioma): lo elige la persona con el selector (cookie
#     caring_lang) o, si no, el de su navegador. Fuera de una sesión (pruebas, scripts), español.

idiomas <- c(es = "Español", en = "English")

.i18n <- new.env(parent = emptyenv())

# Diccionario español -> idioma (vector con nombres). Se lee una vez.
traducciones <- function(lang) {
  if (identical(lang, "es")) return(character())
  if (is.null(.i18n[[lang]])) {
    f <- app_file("i18n", paste0(lang, ".csv"))
    d <- if (file.exists(f)) utils::read.csv(f, encoding = "UTF-8", colClasses = "character", na.strings = character())
         else data.frame(es = character(), en = character())
    d <- d[nzchar(d$es) & nzchar(d[[lang]]), , drop = FALSE]
    .i18n[[lang]] <- stats::setNames(d[[lang]], d$es)
  }
  .i18n[[lang]]
}

# Idioma de la sesión actual
idioma <- function() {
  s <- shiny::getDefaultReactiveDomain()
  l <- if (!is.null(s)) s$userData$idioma
  if (is.null(l)) l <- getOption("caring2.idioma", "es")
  if (l %in% names(idiomas)) l else "es"
}

# Traduce un texto (o varios) al idioma de la sesión. Con argumentos, como sprintf.
t_ <- function(x, ...) {
  l <- idioma()
  if (l != "es" && length(x)) {
    y <- unname(traducciones(l)[x])
    x[!is.na(y)] <- y[!is.na(y)]
  }
  if (...length()) sprintf(x, ...) else x
}

# Textos de www/caring.js y www/editor.js: se escriben t_("…") (la función está en caring.js) y la página
# recibe sus traducciones en window.caringI18n. Se mandan las de todos los textos entre comillas de esos
# archivos que estén en el diccionario (así entran también los de t_(a ? "…" : "…")).
textos_js <- function() {
  if (is.null(.i18n$textos_js)) {
    .i18n$textos_js <- unique(unlist(lapply(c("caring.js", "editor.js"), function(f) {
      l <- paste(readLines(app_file("www", f), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
      m <- regmatches(l, gregexpr('"(?:[^"\\\\\n]|\\\\.)*"', l, perl = TRUE))[[1]]
      vapply(m, function(s) tryCatch(jsonlite::fromJSON(s), error = function(e) ""), "", USE.NAMES = FALSE)
    })))
  }
  .i18n$textos_js
}

traducciones_js <- function(lang) {
  d <- traducciones(lang)
  as.list(d[intersect(textos_js(), names(d))])
}

# <script> con las traducciones de los textos de JavaScript (nada en español)
script_idioma <- function(lang) {
  if (identical(lang, "es")) return(NULL)
  js <- jsonlite::toJSON(traducciones_js(lang), auto_unbox = TRUE)
  shiny::tags$script(shiny::HTML(paste0("window.caringI18n = ", gsub("</", "<\\/", js, fixed = TRUE), ";")))
}

# Traduce los nombres de un vector o lista (las etiquetas de unas opciones: c("Una variable" = "one", …))
t_n <- function(x) { names(x) <- t_(names(x)); x }

# Idioma de una petición: el de la cookie caring_lang si lo eligió la persona; si no, el primero de su
# navegador que tengamos (Accept-Language); si no, español.
idioma_peticion <- function(req) {
  ck <- req$HTTP_COOKIE %||% ""
  m <- regmatches(ck, regexpr("(^|;\\s*)caring_lang=[a-z]{2}", ck))
  if (length(m)) {
    l <- sub(".*=", "", m)
    if (l %in% names(idiomas)) return(l)
  }
  pref <- tolower(substr(trimws(strsplit(req$HTTP_ACCEPT_LANGUAGE %||% "", ",")[[1]]), 1, 2))
  pref <- pref[pref %in% names(idiomas)]
  if (length(pref)) pref[1] else "es"
}

# Selector de idioma: un enlace al otro idioma (lo cambia caringSetLang en www/caring.js y recarga)
selector_idioma <- function(class = "c-lang") {
  otros <- setdiff(names(idiomas), idioma())
  span(class = class, lapply(otros, function(l)
    tags$a(href = "#", lang = l, onclick = sprintf("caringSetLang('%s'); return false;", l), idiomas[[l]])))
}
