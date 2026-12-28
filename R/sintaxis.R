# Aplicar los pasos de otro proyecto ---------------------------------------------------------------------------
# Cada paso del otro proyecto se comprueba, en orden, con los datos de este: solo se aplica si las variables que
# usa existen aquí, son del mismo tipo y, si son categóricas, tienen las mismas categorías, y si el paso funciona.
# Los que no, se dicen con el motivo y no se aplican.

# Variables de los datos `d` que usa un paso (en sus campos, en los nombres de sus listas o en su fórmula)
vars_paso <- function(s, d) {
  if (identical(s$op, "scores")) return(intersect(as.character(unlist(c(s$by, s$requiere))), names(d)))   # lo demás son respuestas y valores
  textos <- function(x) {
    if (is.list(x)) c(names(x), unlist(lapply(x, textos), use.names = FALSE))
    else if (is.character(x)) c(x, names(x)) else names(x)
  }
  campos <- s[setdiff(names(s), c("op", "to", "label", "suffix", "otras", "source", "file", "name", "origin"))]
  v <- textos(campos)
  if (nzchar(s$expr %||% "")) v <- c(v, tryCatch(all.vars(parse(text = s$expr)), error = function(e) character()))
  intersect(unique(v), names(d))
}

# Lo que pide cada paso a los datos: el tipo y las categorías de las variables que usa, tal como estaban en el
# proyecto de origen justo antes de ese paso. Viaja con los pasos en el archivo, para comprobarlos sin los datos.
requisitos_receta <- function(origen, receta, dir_origen = NULL) {
  lapply(receta, function(s) {
    vs <- vars_paso(s, origen)
    req <- lapply(stats::setNames(vs, vs), function(v) list(tipo = var_type(origen[[v]]), categorica = is.factor(origen[[v]]),
                                                            niveles = if (is.factor(origen[[v]])) levels(origen[[v]])))
    if (!isTRUE(s$off)) origen <<- tryCatch(apply_step(origen, s, dir_origen), error = function(e) origen)
    req
  })
}

# Por qué un paso no se puede aplicar a `destino` con lo que pide (`req`, de requisitos_receta). NULL si se puede.
motivo_paso <- function(s, req, destino) {
  if (isTRUE(s$off)) return(t_("Está desactivado en el otro proyecto."))
  if (s$op %in% c("append", "join")) return(t_("Une un archivo que está guardado en el otro proyecto."))
  falta <- setdiff(names(req), names(destino))
  if (length(falta)) return(t_("Aquí no existe: %s.", paste(utils::head(falta, 4), collapse = ", ")))
  for (v in names(req)) {
    a <- req[[v]]; b <- destino[[v]]
    if (!identical(a$tipo, var_type(b)) && !(isTRUE(a$categorica) && is.factor(b)))
      return(t_("%s es %s aquí y %s en el otro proyecto.", v, t_(var_type(b)), t_(a$tipo)))
    if (isTRUE(a$categorica) && !setequal(unlist(a$niveles), levels(b)))
      return(t_("%s no tiene las mismas categorías.", v))
  }
  NULL
}

# Resultado: list(pasos = list(list(paso, etiqueta, ok, motivo)…), aplicables = pasos que se aplican, datos)
pasos_compatibles <- function(destino, receta, requisitos) {
  out <- list(); buenos <- list()
  for (k in seq_along(receta)) {
    s <- receta[[k]]
    etiqueta <- tryCatch(step_label(s), error = function(e) s$op %||% "?")
    motivo <- motivo_paso(s, requisitos[[k]] %||% list(), destino)
    if (is.null(motivo)) {
      r <- tryCatch(apply_step(destino, s, NULL), error = function(e) e)
      if (inherits(r, "error")) motivo <- error_es(r) else { destino <- r; buenos <- c(buenos, list(s)) }
    }
    out <- c(out, list(list(paso = s, etiqueta = etiqueta, ok = is.null(motivo), motivo = motivo %||% "")))
  }
  list(pasos = out, aplicables = buenos, datos = destino)
}

# Archivo de pasos (.json): los pasos y lo que pide cada uno
paquete_pasos <- function(original, receta, dir = NULL, nombre = "") {
  list(caring2 = "pasos", version = 1L, proyecto = nombre %||% "", fecha = format(Sys.time(), "%Y-%m-%d %H:%M"),
       pasos = receta, requisitos = requisitos_receta(original, receta, dir))
}

# Lee un archivo de pasos y comprueba que lo es: solo datos (from_json_data) y pasos conocidos
leer_paquete_pasos <- function(path) {
  if (file.size(path) > 5 * 1024^2) stop(t_("El archivo de pasos es demasiado grande."))
  txt <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  x <- tryCatch(from_json_data(txt), error = function(e) stop(t_("No es un archivo de pasos de caring2.")))
  if (!is.list(x) || !identical(x$caring2, "pasos") || !is.list(x$pasos)) stop(t_("No es un archivo de pasos de caring2."))
  ok <- vapply(x$pasos, function(s) is.list(s) && is.character(s$op) && length(s$op) == 1 && s$op %in% ops_receta, logical(1))
  if (!all(ok)) stop(t_("El archivo tiene pasos que caring2 no conoce."))
  if (length(x$requisitos) != length(x$pasos)) x$requisitos <- vector("list", length(x$pasos))
  x
}
