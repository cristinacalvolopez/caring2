# Aplicar los pasos de otro proyecto ---------------------------------------------------------------------------
# Cada paso del otro proyecto se comprueba, en orden, con los datos de este: solo se aplica si las variables que
# usa existen aquí, son del mismo tipo y, si son categóricas, tienen las mismas categorías, y si el paso funciona.
# Los que no, se dicen con el motivo y no se aplican.

# Variables de los datos `d` que usa un paso (en sus campos, en los nombres de sus listas o en su fórmula)
vars_paso <- function(s, d) {
  textos <- function(x) {
    if (is.list(x)) c(names(x), unlist(lapply(x, textos), use.names = FALSE))
    else if (is.character(x)) c(x, names(x)) else names(x)
  }
  campos <- s[setdiff(names(s), c("op", "to", "label", "suffix", "otras", "source", "file", "name", "origin"))]
  v <- textos(campos)
  if (nzchar(s$expr %||% "")) v <- c(v, tryCatch(all.vars(parse(text = s$expr)), error = function(e) character()))
  intersect(unique(v), names(d))
}

# Por qué un paso no se puede aplicar a `destino`, comparando con `origen` (los datos del otro proyecto justo
# antes de ese paso). NULL si se puede.
motivo_paso <- function(s, origen, destino) {
  if (s$op %in% c("append", "join")) return(t_("Une un archivo que está guardado en el otro proyecto."))
  vs <- vars_paso(s, origen)
  falta <- setdiff(vs, names(destino))
  if (length(falta)) return(t_("Aquí no existe: %s.", paste(utils::head(falta, 4), collapse = ", ")))
  for (v in vs) {
    a <- origen[[v]]; b <- destino[[v]]
    if (!identical(var_type(a), var_type(b)) && !(is.factor(a) && is.factor(b)))
      return(t_("%s es %s aquí y %s en el otro proyecto.", v, t_(var_type(b)), t_(var_type(a))))
    if (is.factor(a) && !setequal(levels(a), levels(b)))
      return(t_("%s no tiene las mismas categorías.", v))
  }
  NULL
}

# Resultado: list(pasos = list(list(paso, etiqueta, ok, motivo)…), aplicables = pasos que se aplican, datos)
pasos_compatibles <- function(destino, origen, receta, dir_origen = NULL) {
  out <- list(); buenos <- list()
  for (s in receta) {
    etiqueta <- tryCatch(step_label(s), error = function(e) s$op)
    motivo <- motivo_paso(s, origen, destino)
    if (is.null(motivo)) {
      r <- tryCatch(apply_step(destino, s, NULL), error = function(e) e)
      if (inherits(r, "error")) motivo <- error_es(r) else { destino <- r; buenos <- c(buenos, list(s)) }
    }
    out <- c(out, list(list(paso = s, etiqueta = etiqueta, ok = is.null(motivo), motivo = motivo %||% "")))
    origen <- tryCatch(apply_step(origen, s, dir_origen), error = function(e) origen)
  }
  list(pasos = out, aplicables = buenos, datos = destino)
}
