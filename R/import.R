# Importación de datos ------------------------------------------------------------
# Convierte cualquier formato admitido en un data.frame "estándar":
#   - categóricas  -> factor (ordinal -> factor ordenado)
#   - numéricas    -> numeric
#   - texto        -> character
#   - fechas       -> Date / POSIXct
# La etiqueta de cada variable se guarda en attr(x, "label").

formatos_admitidos <- c(
  sav = "SPSS", zsav = "SPSS", por = "SPSS", dta = "Stata", sas7bdat = "SAS",
  rds = "R", rdata = "R", rda = "R", csv = "CSV", tsv = "TSV", txt = "Texto",
  xlsx = "Excel", xls = "Excel"
)

file_ext <- function(path) tolower(tools::file_ext(path))

# Archivos de R (.rds, .RData, .rda) en la aplicación ---------------------------------------------
# Leerlos (readRDS/load) puede ejecutar código escondido en el archivo (R ha tenido fallos así, p. ej.
# CVE-2024-27322). Por eso la aplicación solo los admite en el ordenador de cada persona: run_app() (y con
# ella iniciar()) marca la sesión como local. En el servidor (app.R con Shiny Server) no se admiten, salvo
# que se active a propósito con CARING_FORMATOS_R=true. read_any() por sí sola, fuera de la aplicación
# (por ejemplo, en el script de R que se descarga), los sigue leyendo: son los archivos de cada persona.
formatos_r_permitidos <- function() {
  isTRUE(getOption("caring2.local")) || tolower(Sys.getenv("CARING_FORMATOS_R")) %in% c("true", "1", "si", "sí")
}

# Formatos que admite la aplicación en este momento
formatos_app <- function() {
  if (formatos_r_permitidos()) formatos_admitidos else formatos_admitidos[!names(formatos_admitidos) %in% formatos_r]
}

aviso_formatos_r <- "Por seguridad, en el servidor no se admiten archivos de R (.rds, .RData, .rda). Guarda los datos en SPSS (.sav), Stata (.dta) o CSV y vuelve a subirlos. Desde R, por ejemplo: haven::write_sav(datos, \"datos.sav\")."

# Error de formato para un archivo subido a la aplicación; NULL si se admite
error_formato_app <- function(ext) {
  ext <- tolower(ext)
  if (ext %in% formatos_r && !formatos_r_permitidos()) return(t_(aviso_formatos_r))
  if (!ext %in% names(formatos_admitidos)) return(t_("Formato no admitido (.%s).", ext))
  NULL
}

# read_any() para los archivos que llegan a la aplicación (al subirlos y al volver a abrir el proyecto)
read_any_app <- function(path, ext = file_ext(path)) {
  if (tolower(ext) %in% formatos_r && !formatos_r_permitidos()) stop(t_(aviso_formatos_r), call. = FALSE)
  read_any(path, ext)
}

#' Lee un archivo de datos en cualquier formato admitido.
#' @param path ruta del archivo
#' @param ext extensión (por defecto, la del archivo)
#' @export
read_any <- function(path, ext = file_ext(path)) {
  ext <- tolower(ext)
  if (!ext %in% names(formatos_admitidos)) {
    stop(t_("Formato no admitido: .%s. Formatos válidos: %s", ext, paste(names(formatos_admitidos), collapse = ", ")))
  }
  d <- switch(ext,
    sav = , zsav = read_sav_safe(path),
    por = haven::read_por(path, user_na = FALSE),
    dta = read_dta_safe(path),
    sas7bdat = haven::read_sas(path),
    rds = readRDS(path),
    rdata = , rda = read_rdata(path),
    csv = , txt = read_text(path, sep = "auto"),
    tsv = read_text(path, sep = "\t"),
    xlsx = , xls = as.data.frame(readxl::read_excel(path, guess_max = 10000))
  )
  if (!is.data.frame(d)) stop(t_("El archivo no contiene una tabla de datos."))
  standardize_data(d)
}

# Texto UTF-8 leído como Latin-1 ("niÃ±o" en lugar de "niño").
has_mojibake <- function(d) {
  txt <- c(names(d), unlist(lapply(d, function(x) {
    c(attr(x, "label", exact = TRUE), names(attr(x, "labels", exact = TRUE)),
      if (is.character(x)) utils::head(unique(x), 200))
  })))
  txt <- txt[!is.na(txt)]
  any(grepl("\u00C3[\u0080-\u00BF]|\u00C2[\u00A0-\u00BF]", txt, perl = TRUE))
}

read_dta_safe <- function(path) {
  d <- haven::read_dta(path)
  if (has_mojibake(d)) d <- haven::read_dta(path, encoding = "UTF-8")
  d
}

read_sav_safe <- function(path) {
  d <- read_sav_fecha(path, user_na = FALSE)
  if (has_mojibake(d)) d <- read_sav_fecha(path, user_na = FALSE, encoding = "UTF-8")
  d
}

# haven::read_sav() con la fecha de la cabecera corregida.
# La cabecera de un .sav guarda la fecha de creación como «22 Feb 26». Los ficheros
# del CIS la traen como «22 028 26», y ReadStat (la librería de haven) escribe
# entonces en la consola «Invalid date string (length=9): 22 028 26». Es solo un
# metadato y los datos se leen bien, pero el mensaje sale directamente de C y no se
# puede silenciar desde R. Si la fecha no es válida se lee una copia con la fecha
# cambiada por «01 Jan 70», como hace sortCIS (.cis_read_sav).
read_sav_fecha <- function(path, ...) {
  cab <- tryCatch(readBin(path, "raw", 101L), error = function(e) raw(0))
  fecha <- if (length(cab) == 101L) cab[93:101] else raw(0)
  sav <- length(cab) == 101L && all(cab[1:4] != as.raw(0)) && rawToChar(cab[1:4]) %in% c("$FL2", "$FL3")
  mala <- sav && (any(fecha == as.raw(0)) || !grepl("^[0-9]{2} [A-Za-z]{3} [0-9]{2}$", rawToChar(fecha)))
  if (mala) {
    tmp <- tempfile(fileext = paste0(".", tools::file_ext(path)))
    on.exit(unlink(tmp), add = TRUE)
    if (file.copy(path, tmp)) {
      con <- file(tmp, "r+b")
      seek(con, 92L, rw = "write")
      writeBin(charToRaw("01 Jan 70"), con)
      close(con)
      path <- tmp
    }
  }
  haven::read_sav(path, ...)
}

# Números al estilo español en texto: "1.234,50", "980,00", "-3,5".
parse_es_number <- function(x) {
  v <- trimws(x[!is.na(x) & nzchar(trimws(x))])
  if (!length(v)) return(NULL)
  ok <- grepl("^-?(\\d{1,3}(\\.\\d{3})+|\\d+)(,\\d+)?$", v)
  if (!all(ok) || !any(grepl(",|\\.", v))) return(NULL)
  n <- suppressWarnings(as.numeric(gsub(",", ".", gsub(".", "", trimws(x), fixed = TRUE), fixed = TRUE)))
  n[!is.na(x) & !nzchar(trimws(x))] <- NA
  n
}

read_rdata <- function(path) {
  env <- new.env()
  nms <- load(path, envir = env)
  dfs <- Filter(function(n) is.data.frame(env[[n]]), nms)
  if (!length(dfs)) stop(t_("El archivo .RData no contiene ningún data.frame."))
  env[[dfs[1]]]
}

read_text <- function(path, sep = "auto") {
  raw <- readBin(path, "raw", n = min(file.size(path), 1e6))
  enc <- if (validUTF8(rawToChar(raw[raw != as.raw(0)]))) "UTF-8" else "Latin-1"
  d <- data.table::fread(path, sep = sep, encoding = enc, data.table = FALSE,
                         na.strings = c("", "NA", "N/A"), showProgress = FALSE)
  if (enc != "UTF-8") {
    names(d) <- enc2utf8(names(d))
    for (i in seq_along(d)) if (is.character(d[[i]])) d[[i]] <- enc2utf8(d[[i]])
  }
  d
}

clean_names <- function(x) {
  x <- trimws(enc2utf8(as.character(x)))
  x[!nzchar(x)] <- "var"
  x <- gsub("\\s+", "_", x)
  x <- gsub("[\"'`:]", "", x)
  make.unique(x, sep = "_")
}

# ¿Son etiquetas que solo repiten el número, y con decimales? Algunos estudios del CIS
# etiquetan así cada valor de PESO («2,87887» = 2,87887): no dicen nada y convertirían un
# peso en una categórica con miles de categorías.
etiquetas_del_numero <- function(x) {
  l <- attr(x, "labels", exact = TRUE)
  if (!is.numeric(x) || !is.numeric(l) || !isTRUE(any(l != round(l), na.rm = TRUE))) return(FALSE)
  n <- suppressWarnings(as.numeric(sub(",", ".", trimws(names(l)), fixed = TRUE)))
  isTRUE(all(abs(n - unname(l)) < 1e-4))
}

standardize_data <- function(d) {
  d <- as.data.frame(d, stringsAsFactors = FALSE)
  names(d) <- clean_names(names(d))
  n <- nrow(d)
  for (v in names(d)) {
    x <- d[[v]]
    lab <- attr(x, "label", exact = TRUE)
    codes <- NULL
    if (inherits(x, "haven_labelled") && etiquetas_del_numero(x)) x <- haven::zap_labels(x)
    if (inherits(x, "haven_labelled")) {
      labs <- attr(x, "labels", exact = TRUE)
      if (length(labs)) {
        # etiquetas de valor vacías o en blanco: se usa el código («1») como etiqueta
        vacia <- is.na(names(labs)) | !nzchar(trimws(names(labs)))
        if (any(vacia)) {
          names(labs)[vacia] <- as.character(unname(labs[vacia]))
          attr(x, "labels") <- labs
        }
      }
      vals <- unique(stats::na.omit(as.vector(haven::zap_labels(x))))
      if (length(labs) && length(vals) && all(vals %in% labs)) {
        x <- haven::as_factor(x, levels = "labels")
        x <- droplevels_keep(x, labs)
        codes <- stats::setNames(as.character(unname(labs)), names(labs))   # etiqueta -> código original
      } else {
        codes <- if (length(labs)) stats::setNames(as.character(unname(labs)), names(labs))
        x <- as.vector(haven::zap_labels(x))
      }
    }
    if (is.logical(x)) x <- factor(x, levels = c(FALSE, TRUE), labels = c("No", "Sí"))
    if (is.character(x)) {
      x[!is.na(x) & !nzchar(trimws(x))] <- NA
      u <- length(unique(stats::na.omit(x)))
      num <- suppressWarnings(as.numeric(x))
      es <- if (u > 0 && !all(is.na(num) == is.na(x))) parse_es_number(x)
      if (u > 0 && all(is.na(num) == is.na(x))) {
        x <- num
      } else if (!is.null(es)) {
        x <- es
      } else if (u > 0 && u <= 50 && (u < sum(!is.na(x)) || u <= 2)) {
        x <- factor(x)
      }
    }
    if (inherits(x, "POSIXlt")) x <- as.POSIXct(x)
    # Una categoría llamada NA (factores con addNA, algunos .rds/.RData) es un valor perdido;
    # las categorías sin texto se rotulan para que se vean en tablas y gráficos.
    if (is.factor(x)) {
      lv <- levels(x)
      if (anyNA(lv) || any(!nzchar(trimws(lv)))) {
        ord <- is.ordered(x)
        xc <- as.character(x)
        xc[!is.na(xc) & !nzchar(trimws(xc))] <- "(sin etiqueta)"
        lv2 <- unique(ifelse(!nzchar(trimws(lv[!is.na(lv)])), "(sin etiqueta)", lv[!is.na(lv)]))
        x <- factor(xc, levels = lv2, ordered = ord)
      }
    }
    attributes_clean <- !(is.factor(x) || inherits(x, c("Date", "POSIXct")))
    if (attributes_clean) attributes(x) <- NULL
    if (!is.null(lab) && nzchar(lab)) attr(x, "label") <- as.character(lab)
    if (length(codes)) attr(x, "codes") <- codes
    d[[v]] <- x
  }
  rownames(d) <- NULL
  d
}

# Mantiene todas las categorías etiquetadas (aunque no aparezcan) en su orden.
droplevels_keep <- function(x, labs) {
  lv <- names(labs)
  lv <- unique(c(lv[lv %in% levels(x)], levels(x)))
  factor(as.character(x), levels = lv)
}

# Metadatos ----------------------------------------------------------------------

var_type <- function(x) {
  if (is.ordered(x)) "ordinal"
  else if (is.factor(x)) "categórica"
  else if (inherits(x, c("Date", "POSIXct"))) "fecha"
  else if (is.numeric(x)) "numérica"
  else "texto"
}

# Cómo se llama una variable en pantalla. Por defecto: su etiqueta o, si no la tiene, un nombre legible (humanize_name).
# Dentro de Explorar, explore_from_spec() fija la opción `caring.nombres` según lo elegido en «Nombres de las variables»
# y entonces se usa nombre_mostrado(): etiqueta (o el nombre si no la tiene), solo el nombre, o nombre y etiqueta.
var_label <- function(d, v) {
  l <- attr(d[[v]], "label", exact = TRUE)
  modo <- getOption("caring.nombres")
  if (!is.null(modo)) return(nombre_mostrado(v, l, modo))
  if (is.null(l) || !nzchar(l)) humanize_name(v) else l
}

nombres_choices <- c("Etiqueta (o el nombre si no la tiene)" = "etiqueta", "Solo el nombre" = "nombre",
                     "Nombre y etiqueta" = "ambos")

# `v` es el nombre, `etiqueta` la etiqueta (puede faltar o ser igual al nombre) y `modo` uno de nombres_choices.
nombre_mostrado <- function(v, etiqueta = NULL, modo = "etiqueta") {
  tiene <- length(etiqueta) == 1 && !is.na(etiqueta) && nzchar(etiqueta) && !identical(as.character(etiqueta), v)
  switch(modo, nombre = v, ambos = if (tiene) paste0(v, ": ", etiqueta) else v, if (tiene) etiqueta else v)
}

# Propuesta de etiqueta a partir del nombre: "confianza_ciencia" → "Confianza ciencia",
# "nivelEstudios" → "Nivel estudios". Los nombres tipo código (P12, v3_1) se dejan igual.
humanize_name <- function(v) {
  if (grepl("^[[:alpha:]]{0,3}[0-9]+([_.][0-9]+)*[[:alpha:]]?$", v)) return(v)
  x <- gsub("([[:lower:]])([[:upper:]])", "\\1 \\2", v)
  x <- gsub("[_.]+", " ", x)
  x <- trimws(gsub("\\s+", " ", x))
  if (!nzchar(x)) return(v)
  words <- strsplit(x, " ")[[1]]
  words <- ifelse(words == toupper(words) & nchar(words) > 1, words, tolower(words))   # respeta siglas (CIS, PIB)
  x <- paste(words, collapse = " ")
  paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
}

# Variables sin etiqueta propia (para avisar y proponer una).
unlabelled_vars <- function(d) {
  names(d)[vapply(names(d), function(v) {
    l <- attr(d[[v]], "label", exact = TRUE)
    is.null(l) || !nzchar(l)
  }, logical(1))]
}

# Formato español: coma decimal y punto de miles solo a partir de 10.000 (RAE).
fmt_num <- function(x, digits = 2) {
  # en español, 1.234,5 (sin separador de miles por debajo de 10.000); en inglés, 1,234.5
  en <- identical(idioma(), "en")
  dec <- if (en) "." else ","; mil <- if (en) "," else "."
  out <- formatC(x, format = "f", digits = digits, big.mark = mil, decimal.mark = dec)
  small <- !is.na(x) & abs(x) < 10000
  if (!en) out[small] <- formatC(x[small], format = "f", digits = digits, big.mark = "", decimal.mark = dec)
  out[is.na(x)] <- "—"
  out
}

fmt_int <- function(x) fmt_num(round(as.numeric(x)), 0)

# Norma de caring2: el símbolo % va pegado al número, sin espacio delante («51,2%»), en la pantalla, los
# gráficos, las exportaciones y los textos de ayuda. Lo comprueba tests/testthat/test-estilo-textos.R.
fmt_pct <- function(x, digits = 1) paste0(fmt_num(100 * x, digits), "%")

var_info <- function(d) {
  if (!ncol(d)) {
    return(data.frame(nombre = character(), etiqueta = character(), tipo = character(),
                      valores = character(), perdidos = numeric()))
  }
  do.call(rbind, lapply(names(d), function(v) {
    x <- d[[v]]
    tipo <- var_type(x)
    valores <- switch(tipo,
      "categórica" = , "ordinal" = {
        lv <- levels(x)
        if (length(lv) <= 3) paste(lv, collapse = ", ") else t_("%s categorías", length(lv))
      },
      "numérica" = if (all(is.na(x))) "—" else {
        r <- range(x, na.rm = TRUE)
        dg <- if (all(x == round(x), na.rm = TRUE)) 0 else if (diff(r) >= 100) 0 else 2
        paste(fmt_num(r[1], dg), "–", fmt_num(r[2], dg))
      },
      "fecha" = if (all(is.na(x))) "—" else paste(min(x, na.rm = TRUE), "–", max(x, na.rm = TRUE)),
      paste(length(unique(stats::na.omit(x))), "valores distintos")
    )
    lab <- attr(x, "label", exact = TRUE)
    data.frame(nombre = v, etiqueta = if (is.null(lab)) "" else lab, tipo = tipo,
               valores = valores, perdidos = mean(is.na(x)), stringsAsFactors = FALSE)
  }))
}

categorical_vars <- function(d) names(d)[vapply(d, is.factor, logical(1))]
numeric_vars <- function(d) names(d)[vapply(d, is.numeric, logical(1))]
