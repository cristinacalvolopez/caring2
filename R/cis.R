# Estudios del CIS --------------------------------------------------------------------
# Si el archivo subido es un estudio del CIS, se ofrece armonizar sus variables
# sociodemográficas y, si se quiere, recodificar las de voto (las que tienen partidos
# como categorías). Lo hacen cisConvert() y recodeParties(), copiadas de sortCIS
# (R/cisConvert*.R y R/recodeParties.R), así que no hace falta tener el paquete instalado.
#
# Es un paso más del historial (op = "cis"): se puede quitar y volver a añadir, y
# aparece en el script descargable. Añade a los datos las variables armonizadas, las
# escalas y Likert convertidas y la familia política de las de voto; las del archivo
# original no se tocan. Las armonizadas y las de partidos quedan en dos grupos de variables.

cis_ext <- c("sav", "dta")

# Las armonizadas, en el orden en que caring2 las pone en los datos
cis_armonizadas <- c("genero", "generacion", "edad", "ecivil", "ideologia", "religion",
                     "estudios", "actividad", "ocupacion", "ingresos", "clase")

cis_tabla_partidos <- function() ext_file("partidos.tsv")

# Las primeras filas de un .sav o .dta: bastan para las etiquetas
cis_cabecera <- function(path, ext = file_ext(path)) {
  suppressWarnings(if (ext == "dta") haven::read_dta(path, n_max = 20) else read_sav_fecha(path, n_max = 20))
}

# Las variables cuyas categorías son partidos, con el criterio de recodeParties(). Antes se
# descartan de golpe las que no tienen ni tres etiquetas de partido: mirar una a una las de
# PESO, con miles de etiquetas, tarda casi un minuto en algunos estudios.
cis_variables_partidos <- function(h) {
  tab <- .cis_read_parties(cis_tabla_partidos())
  claves <- tab$key[!startsWith(tab$familia, "(") & nzchar(tab$id)]
  names(h)[vapply(names(h), function(v) {
    et <- names(attr(h[[v]], "labels"))
    if (length(et) < 3 || grepl("^IA_", v, ignore.case = TRUE)) return(FALSE)
    hay <- .cis_party_key(et) %in% claves | .cis_party_key(gsub("\\([^)]*\\)", " ", et)) %in% claves
    sum(hay) >= 3 && .cis_is_party(h[[v]], tab)
  }, logical(1))]
}

# ¿Es un estudio del CIS? Devuelve NULL o list(estudio, conceptos, partidos), donde
# partidos son las variables del archivo cuyas categorías son partidos.
# Lee solo las primeras filas: bastan las etiquetas. Usa los mismos patrones con
# los que cisConvert() detecta cada concepto.
es_cis <- function(path, file_name = basename(path), min_conceptos = 3) {
  ext <- file_ext(file_name)
  if (!ext %in% cis_ext || !file.exists(path)) return(NULL)
  h <- tryCatch(cis_cabecera(path, ext), error = function(e) NULL)
  if (is.null(h) || !ncol(h)) return(NULL)
  et <- .cis_norm(vapply(h, .cis_label, character(1)))
  hay <- vapply(.CIS_PATTERN, function(p) any(vapply(p, function(q) any(grepl(q, et)), logical(1))), logical(1))
  if (sum(hay) < min_conceptos) return(NULL)
  estudio <- .cis_get_study(h, file_name)
  if (is.na(estudio)) return(NULL)
  partidos <- tryCatch(cis_variables_partidos(h), error = function(e) character())
  list(estudio = as.numeric(estudio), conceptos = names(.CIS_PATTERN)[hay], partidos = partidos)
}

# La casilla para recodificar las variables de voto, marcada de entrada; nada si el
# estudio no tiene ninguna.
cis_casilla_partidos <- function(id, cis) {
  n <- length(cis$partidos)
  if (!n) return(NULL)
  checkboxInput(id, value = TRUE, width = "100%", label =
    if (n == 1) t_("Recodificar también la variable de voto o de partidos: se añade detrás su familia política")
    else t_("Recodificar también las %s variables de voto y de partidos: detrás de cada una se añade su familia política", n))
}

# Paso del historial para un estudio detectado. Los nombres de los grupos y el rótulo de las
# variables de voto quedan en el paso, en el idioma de quien lo crea, para que no cambien al
# volver a aplicarlo.
cis_step <- function(cis, archivo, partidos = TRUE) {
  partidos <- isTRUE(partidos) && length(cis$partidos) > 0
  c(list(op = "cis", estudio = cis$estudio, archivo = basename(archivo), partidos = partidos,
         grupos = c(list(sociodem = t_("Sociodemográficas")), if (partidos) list(partidos = t_("Partidos")))),
    if (partidos) list(rotulo = t_("(agrupación)")))
}

# Los pasos de grupos guardan el estado completo: los que van detrás del paso del CIS
# (el i-ésimo) tienen que llevar sus grupos (poner = TRUE) o dejar de llevarlos, si ese
# paso se quita o se desactiva y sus variables desaparecen.
cis_en_grupos <- function(recipe, i, original, dir, poner = TRUE) {
  despues <- which(seq_along(recipe) > i & vapply(recipe, function(s) identical(s$op, "vgroups"), logical(1)))
  if (!length(despues)) return(recipe)
  paso <- recipe[[i]]
  paso$off <- NULL
  g <- tryCatch(attr(apply_step(original, paso, dir), "vgroups", exact = TRUE), error = function(e) NULL)
  for (k in despues) {
    grupos <- recipe[[k]]$groups %||% list()
    for (x in g) {
      j <- match(x$name, vapply(grupos, function(y) trimws(y$name %||% ""), ""))
      if (poner) {
        if (is.na(j)) grupos <- c(grupos, list(x))
        else grupos[[j]]$vars <- union(unlist(grupos[[j]]$vars), x$vars)
      } else if (!is.na(j)) {
        grupos[[j]]$vars <- setdiff(unlist(grupos[[j]]$vars), x$vars)
        if (!length(grupos[[j]]$vars)) grupos <- grupos[-j]
      }
    }
    recipe[[k]]$groups <- grupos
  }
  recipe
}

# Variables del archivo que se llaman exactamente igual que una de las que añade la
# armonización y que ya usan los pasos del historial. Al poner el paso del CIS delante,
# la original pasa a llamarse _ORIG y esos pasos usarían sin avisar la armonizada.
cis_choques <- function(original, recipe, archivo, estudio = NULL) {
  if (!length(recipe)) return(character())
  nuevas <- names(cis_convertido(archivo, estudio)$datos)
  v <- intersect(names(original), nuevas)
  if (!length(v)) return(character())
  refs <- as.character(unlist(recipe, use.names = FALSE))
  v[vapply(v, function(x) any(refs == x) || any(grepl(paste0("(^|[^[:alnum:]_.])", x, "($|[^[:alnum:]_.])"), refs)), logical(1))]
}

# Lo que devuelve cisConvert() ya leído con las reglas de caring2. Se guarda en
# memoria por archivo, porque la receta se vuelve a aplicar a menudo.
cis_cache <- new.env(parent = emptyenv())

# NAs = TRUE: en todas las armonizadas los N.S. y N.C. son valores perdidos (sortCIS,
# por defecto, los deja como categorías en las que no tienen orden).
cis_clave <- function(archivo, estudio = NULL) {
  if (!file.exists(archivo)) stop(t_("No encuentro el archivo del estudio del CIS: %s", archivo))
  inf <- file.info(archivo)
  paste(normalizePath(archivo), inf$size, as.numeric(inf$mtime), estudio %||% "")
}

cis_guardar <- function(key, r) {
  if (length(ls(cis_cache)) > 20) rm(list = ls(cis_cache), envir = cis_cache)
  cis_cache[[key]] <- r
  r
}

cis_convertido <- function(archivo, estudio = NULL) {
  key <- cis_clave(archivo, estudio)
  if (!is.null(cis_cache[[key]])) return(cis_cache[[key]])
  utils::capture.output(conv <- suppressWarnings(cisConvert(
    archivo, output = "full", study = estudio, write = FALSE, verbose = FALSE, NAs = TRUE)))
  ext <- file_ext(archivo)
  orig <- suppressWarnings(if (ext == "dta") haven::read_dta(archivo, n_max = 0) else read_sav_fecha(archivo, n_max = 0))
  # las generaciones antiguas con menos del 3% se unen a la primera que llega
  conv <- standardize_data(groupGenerations(as.data.frame(conv)))
  # nuevas: las armonizadas (siempre, aunque el archivo ya traiga una con ese
  # nombre) y las escalas y Likert convertidas, que van en minúsculas. Las
  # originales que cisConvert() renombra con _ORIG ya están en los datos.
  harm <- intersect(c("orden", "numentr", cis_armonizadas), names(conv))
  otras <- setdiff(names(conv), c(clean_names(names(orig)), harm))
  nuevas <- c(harm, otras[!grepl("_ORIG[0-9]*$", otras)])
  cis_guardar(key, list(datos = conv[nuevas], n = nrow(conv)))
}

# La familia política de las variables de partidos: list(datos, de), donde `de` es la
# variable de la que sale cada columna. Solo quedan las categorías con casos, cada una
# con su código común a todos los estudios.
cis_partidos <- function(archivo, estudio = NULL) {
  key <- paste("partidos", cis_clave(archivo, estudio))
  if (!is.null(cis_cache[[key]])) return(cis_cache[[key]])
  utils::capture.output(r <- suppressWarnings(recodeParties(
    archivo, variables = cis_variables_partidos(cis_cabecera(archivo)), factors = FALSE, study = estudio,
    table = cis_tabla_partidos(), verbose = FALSE)))
  hechas <- attr(r, "recoded")
  orig <- names(r)[!names(r) %in% hechas$new]
  cols <- as.data.frame(r)[hechas$new]
  for (v in names(cols)) {
    lv <- attr(cols[[v]], "labels")
    attr(cols[[v]], "labels") <- lv[lv %in% unclass(cols[[v]])]
  }
  cis_guardar(key, list(datos = standardize_data(cols), de = clean_names(orig)[match(hechas$variable, orig)]))
}

#' Añade las variables armonizadas de un estudio del CIS.
#'
#' Aplica cisConvert() (de sortCIS, incluida en caring2) al archivo original del
#' estudio y añade a `datos`, delante, las variables armonizadas (genero,
#' generacion, edad, ecivil, ideologia, religion, estudios, actividad, ocupacion,
#' ingresos, clase),
#' las claves orden y numentr, y las escalas y Likert convertidas. En las armonizadas,
#' los N.S. y N.C. quedan como valores perdidos, y en `generacion` las generaciones
#' antiguas con menos del 3% de los casos se unen a la siguiente (ver groupGenerations()).
#' Con `partidos = TRUE` añade además, detrás de cada variable cuyas categorías son
#' partidos (intención y recuerdo de voto, simpatía...), su familia política, con el
#' sufijo `_fam` (ver recodeParties()).
#' @param datos data.frame leído con read_any() del mismo archivo
#' @param archivo ruta del .sav o .dta original del CIS
#' @param estudio número de estudio (por defecto, el que traiga el archivo)
#' @param partidos si se recodifican las variables de voto y partidos
#' @param grupos nombres de los grupos de variables que se crean: list(sociodem, partidos).
#'   Por defecto, ninguno.
#' @param rotulo en lugar de «(agrupación)», con el que acaba la etiqueta de las variables
#'   de partidos añadidas
#' @export
cis_armonizar <- function(datos, archivo, estudio = NULL, partidos = FALSE, grupos = NULL, rotulo = NULL) {
  conv <- cis_convertido(archivo, estudio)
  if (nrow(datos) != conv$n) {
    stop(t_("Las variables del CIS se calculan caso a caso sobre el archivo original: este paso tiene que ir antes de filtrar, quitar o añadir casos."))
  }
  nuevas <- names(conv$datos)
  # Como en cisConvert(): la original que se llama igual que una nueva (sin
  # distinguir mayúsculas, porque SPSS no las distingue: ESCIDEOL y escideol) se
  # conserva con el sufijo _ORIG.
  sets <- attr(datos, "mrsets", exact = TRUE)
  g <- attr(datos, "vgroups", exact = TRUE) %||% list()
  antes <- names(datos)
  for (v in names(datos)[tolower(names(datos)) %in% tolower(nuevas)]) {
    nn <- paste0(v, "_ORIG")
    while (tolower(nn) %in% tolower(c(names(datos), nuevas))) nn <- paste0(nn, "1")
    names(datos)[names(datos) == v] <- nn
  }
  out <- cbind(conv$datos, datos)
  # cada variable de partidos, detrás de su original
  familias <- character()
  par <- if (isTRUE(partidos)) cis_partidos(archivo, estudio)
  if (length(par$de)) {
    orden <- names(out)
    for (i in seq_along(par$de)) {
      nn <- names(par$datos)[i]
      while (tolower(nn) %in% tolower(c(names(out), familias))) nn <- paste0(nn, "_r")
      familias <- c(familias, nn)
      orden <- append(orden, nn, after = match(names(datos)[match(par$de[i], antes)], orden, nomatch = length(orden)))
    }
    nuevas_par <- stats::setNames(par$datos, familias)
    if (!is.null(rotulo)) for (v in familias) {
      attr(nuevas_par[[v]], "label") <- sub("\\(agrupación\\)$", rotulo, attr(nuevas_par[[v]], "label", exact = TRUE))
    }
    out <- cbind(out, nuevas_par)[orden]
  }
  miembros <- list(sociodem = intersect(cis_armonizadas, nuevas), partidos = familias)
  for (k in intersect(names(grupos), names(miembros))) {
    nm <- grupos[[k]]
    if (length(miembros[[k]])) g[[nm]] <- list(name = nm, vars = union(g[[nm]]$vars, miembros[[k]]))
  }
  if (!is.null(sets)) attr(out, "mrsets") <- sets
  if (length(g)) attr(out, "vgroups") <- g
  out
}
