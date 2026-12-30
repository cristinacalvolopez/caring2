# Árbol de segmentación (paso Análisis) -------------------------------------------------------
# CHAID (mchaid::mchaid, dependiente cualitativa) o AID (mchaid::maid, dependiente numérica).
# No es una red de netCoin: net_build() devuelve el ajuste, y el dibujo (página interactiva e
# imagen) se hace aquí.

es_arbol <- function(x) inherits(x, c("mchaid", "maid"))

arbol_tramos <- 5       # las numéricas explicativas con más valores que estos se cortan en tramos…
arbol_max_valores <- 20 # …cuando tienen más valores distintos que estos
arbol_max_categorias <- 30

# Tamaños mínimos (casos para dividir un nodo y casos de cada nodo hijo) si no se indican
arbol_minimos <- function(n) if (n < 500) list(minsplit = 100, minnode = 50) else list(minsplit = 200, minnode = 100)

# Número escrito en una casilla; NULL si está vacía o no vale
arbol_numero <- function(x, minimo = 1) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) == 1 && !is.na(x) && x >= minimo) round(x)
}

# Nivel de significación escrito en una casilla (entre 0 y 1); NULL si está vacía o no vale
arbol_alfa <- function(x) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) == 1 && !is.na(x) && x > 0 && x < 1) x
}

# Modalidades del dibujo (las mismas para mchaid::tree_html y para plot()). Qué puede dibujar cada nodo
# depende del método; el diagrama de caja de CHAID exige una dependiente ordinal.
arbol_estilos <- c("Cajas" = "boxes", "Clásico" = "classic")
arbol_nodos <- function(metodo, ordenada = FALSE) {
  if (metodo == "AID") c("Diagrama de caja" = "box", "Barra: diferencia con la media" = "bar",
                         "Caja y barra" = "both", "Caja y casos como puntos" = "dots")
  else c("Barra de porcentajes" = "bar", if (ordenada) c("Diagrama de caja" = "box"))
}
arbol_bigotes <- c("Percentiles 5 y 95" = "p5", "Mínimo y máximo" = "minmax",
                   "1,5 veces el rango intercuartílico" = "tukey")

# De la especificación, solo los argumentos que valen para este árbol
arbol_grafico <- function(spec, metodo, ordenada) {
  if (identical(spec$treestyle, "classic")) return(list(treestyle = "classic"))   # el clásico no admite los demás
  uno <- function(x, validos) if (length(x) == 1 && x %in% validos) x
  compact(list(treestyle = "boxes",
               nodeplot = uno(spec$nodeplot, arbol_nodos(metodo, ordenada)),
               whisker = uno(spec$whisker, arbol_bigotes),
               shade = if (isFALSE(spec$shade)) FALSE))
}

arbol_build <- function(d, spec) {
  dep <- spec$dep[nzchar(spec$dep %||% "")]
  if (length(dep) != 1) stop(t_("Elige la variable que quieres explicar."))
  vars <- setdiff(spec$vars %||% character(), dep)
  if (!length(vars)) stop(t_("Elige al menos una variable explicativa."))
  for (v in c(dep, vars)) need_var(d, v)
  w <- if (length(spec$weight) && nzchar(spec$weight)) spec$weight
  if (!is.null(w)) need_var(d, w)

  dd <- as.data.frame(d)[c(dep, vars)]
  for (v in names(dd)) {
    x <- dd[[v]]
    if (is.character(x)) dd[[v]] <- factor(x)
    else if (is.factor(x)) dd[[v]] <- droplevels(x)
    else if (!is.numeric(x) && !is.logical(x)) stop(t_("«%s» no es una variable numérica ni categórica.", var_label(d, v)))
    if (is.factor(dd[[v]]) && nlevels(dd[[v]]) > arbol_max_categorias) {
      stop(t_("«%s» tiene demasiadas categorías (más de %s): agrúpalas antes en Datos.", var_label(d, v), arbol_max_categorias))
    }
  }
  numerica <- is.numeric(dd[[dep]]) || is.logical(dd[[dep]])

  # Casos que entran: con respuesta, con peso y, salvo que los perdidos sean una categoría, completos
  pesos <- if (!is.null(w)) as.numeric(d[[w]])
  ok <- !is.na(dd[[dep]])
  if (!is.null(pesos)) ok <- ok & !is.na(pesos) & pesos > 0
  if (!isTRUE(spec$missing)) ok <- ok & stats::complete.cases(dd)
  n <- sum(ok)
  if (!n) stop(t_("No queda ningún caso con datos en todas las variables elegidas."))
  dd <- dd[ok, , drop = FALSE]
  for (v in names(dd)) if (is.factor(dd[[v]])) dd[[v]] <- droplevels(dd[[v]])

  # En el árbol se ven las etiquetas, no los nombres: se ajusta con las columnas ya renombradas
  nombres <- make.unique(unname(vapply(c(dep, vars), function(v) var_label(d, v), "")), sep = " ")
  names(dd) <- nombres
  continuas <- nombres[-1][vapply(dd[nombres[-1]], function(x) is.numeric(x) && length(unique(x[!is.na(x)])) > arbol_max_valores, logical(1))]

  args <- list(formula = stats::as.formula(call("~", as.name(nombres[1]), quote(.))), data = quote(dd),
               maxlevels = arbol_max_categorias, missing = isTRUE(spec$missing))
  if (length(continuas)) args$xtile <- stats::setNames(rep(arbol_tramos, length(continuas)), continuas)
  if (!is.null(pesos)) {
    # mchaid toma los pesos como número de casos: se ajustan para que sumen los de la muestra
    dd$.pesos_arbol <- pesos[ok] / mean(pesos[ok])
    args$weights <- quote(.pesos_arbol)
    args$formula <- stats::as.formula(call("~", as.name(nombres[1]), call("-", quote(.), quote(.pesos_arbol))))
  }
  minimos <- arbol_minimos(n)
  args$minsplit <- arbol_numero(spec$minsplit) %||% minimos$minsplit
  args$minnode <- arbol_numero(spec$minnode) %||% minimos$minnode
  args$maxbranch <- arbol_numero(spec$depth)          # sin indicar, la profundidad de cada función
  args$mergalpha <- arbol_alfa(spec$mergalpha) %||% 0.95
  args$spltalpha <- arbol_alfa(spec$spltalpha) %||% 0.05
  if (isTRUE(spec$exhaust)) args$exhaust <- TRUE
  # Divisiones forzadas: la primera variable en el primer nivel, la segunda en el segundo…
  forzadas <- intersect(spec$forcevars, vars)
  if (length(forzadas)) {
    args$forcevars <- nombres[1 + match(forzadas, vars)]
    if (!is.null(args$maxbranch) && args$maxbranch < length(forzadas)) {
      stop(t_("La profundidad máxima no puede ser menor que el número de variables forzadas."))
    }
    if (numerica && is.null(args$maxbranch)) args$maxbranch <- max(3, length(forzadas))
  }

  set.seed(1)                                          # los empates se deshacen al azar
  fun <- if (numerica) quote(mchaid::maid) else quote(mchaid::mchaid)
  fit <- eval(as.call(c(fun, args)))
  if (sum(fit$N_clusters) <= 1) {
    stop(t_("El árbol no tiene ninguna división: ninguna variable separa de forma significativa o los nodos mínimos son demasiado grandes (%s casos para dividir un nodo y %s en cada nodo nuevo).",
            args$minsplit, args$minnode))
  }
  metodo <- if (numerica) "AID" else "CHAID"
  ordenada <- is.ordered(dd[[nombres[1]]])
  attr(fit, "arbol") <- list(metodo = metodo, ordenada = ordenada, grafico = arbol_grafico(spec, metodo, ordenada),
                             n = n, filas = which(ok), nodos = fit$N_clusters,
                             minsplit = args$minsplit, minnode = args$minnode,
                             main = nz(spec$title), note = nz(spec$note), spltalpha = args$spltalpha,
                             args = args[setdiff(names(args), c("formula", "data", "weights"))])
  attr(fit, "arbol") <- c(attr(fit, "arbol"), arbol_numeracion(fit))
  fit
}

# Número (el del dibujo) y definición de cada nodo final, en el orden en que los guarda mchaid
arbol_numeracion <- function(fit) {
  tmp <- tempfile("arbol-")
  on.exit(unlink(tmp, recursive = TRUE))
  nodos <- mchaid::tree_html(fit, language = idioma(), dir = tmp)$data$nodes
  finales <- Filter(function(x) isTRUE(x$leaf), nodos)
  finales <- finales[order(vapply(finales, function(x) as.integer(x$term), 0L))]
  defs <- vapply(finales, function(x) as.character(x$def), "")
  list(numeros = vapply(finales, function(x) as.integer(x$id), 0L),
       defs = gsub(" in {", t_(" en {"), defs, fixed = TRUE))
}

# Página interactiva autocontenida (la de mchaid::tree_html, con sus archivos dentro)
arbol_render_html <- function(fit, out_file) {
  tmp <- tempfile("arbol-")
  on.exit(unlink(tmp, recursive = TRUE))
  a <- attr(fit, "arbol")
  do.call(mchaid::tree_html, c(list(fit, main = a$main, note = a$note, language = idioma(), dir = tmp), a$grafico))
  writeLines(inline_html(tmp), out_file, useBytes = TRUE)
  invisible(out_file)
}

# Gráfico fijo (en pantalla, informes y presentaciones): lo dibuja mchaid, sin necesidad de Chrome
arbol_png <- function(fit, png_file) {
  a <- attr(fit, "arbol")
  dibuja <- function(archivo, ancho, alto) {
    grDevices::png(archivo, width = ancho, height = alto, units = "in", res = 160,
                   type = if (capabilities("cairo")) "cairo" else getOption("bitmapType"))
    disp <- grDevices::dev.cur()
    on.exit(grDevices::dev.off(disp))
    do.call(graphics::plot, c(list(fit, main = a$main, note = a$note, language = idioma()), a$grafico))
  }
  tryCatch({
    # primera pasada para saber el tamaño que pide el árbol
    prueba <- tempfile(fileext = ".png")
    on.exit(unlink(prueba))
    tam <- dibuja(prueba, 10, 8)
    dibuja(png_file, max(tam[["width"]], 6), max(tam[["height"]], 4))
    png_file
  }, error = function(e) {
    message("No se pudo dibujar la imagen del árbol: ", conditionMessage(e))
    png_registrar_error(e)
    NULL
  })
}
