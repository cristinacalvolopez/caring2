# Conjuntos de respuesta múltiple ----------------------------------------------------------
# Un conjunto agrupa varias variables que juntas responden a una pregunta de respuesta
# múltiple. Se define como un paso más del historial (op = "mrset") y se guarda en
# attr(datos, "mrsets"). Tres tipos:
#   dicotomias: una variable por opción; cuenta como marcada si vale `value` (Sí, 1...)
#   categorias: una variable por mención (1.ª, 2.ª...); las opciones son sus categorías
#   texto:      una variable de texto con las opciones separadas por `sep`

mr_types <- c("Dicotomías (una variable por opción)" = "dicotomias",
              "Categorías (una variable por mención)" = "categorias",
              "Texto con separador (una sola variable)" = "texto")

mrsets <- function(d) attr(d, "mrsets", exact = TRUE) %||% list()

# Valores que significan lo mismo que el elegido: "Sí" y su código original (1), en
# cualquiera de las variables. Así cuenta igual una variable leída como categórica
# (Sí/No) y otra que quedó numérica (1/2) por tener algún valor sin etiqueta.
mr_equivalent_values <- function(d, vars, value) {
  out <- value
  for (v in vars) {
    codes <- attr(d[[v]], "codes", exact = TRUE)
    if (length(codes)) {
      out <- c(out, codes[names(codes) == value], names(codes)[codes == value])
    }
  }
  num <- suppressWarnings(as.numeric(out))
  out <- c(out, as.character(num[!is.na(num)]))      # "1" y "1.0" son lo mismo
  unique(out[!is.na(out) & nzchar(out)])
}

# Nombres de las opciones de un conjunto de dicotomías: la etiqueta de cada variable;
# si varias comparten etiqueta (suele ser el texto de la pregunta), el nombre de la variable.
mr_option_names <- function(d, vars) {
  labs <- vapply(vars, function(v) var_label(d, v), "")
  dup <- duplicated(labs) | duplicated(labs, fromLast = TRUE)
  if (all(dup)) return(unname(vars))
  labs[dup] <- paste0(labs[dup], " (", vars[dup], ")")
  unname(labs)
}

# Variables de un conjunto que no tienen ninguna respuesta marcada (para avisar).
mr_empty_options <- function(d, set) {
  set <- mr_raw_set(set)                  # se avisa por cada variable, antes de juntar opciones
  m <- mr_incidences(d, set)
  vacias <- names(m)[colSums(m, na.rm = TRUE) == 0]
  if (!length(vacias) || set$type != "dicotomias") return(list(opciones = vacias, detalle = character()))
  idx <- match(vacias, names(m))
  detalle <- vapply(set$vars[idx], function(v) {
    vals <- if (is.factor(d[[v]])) levels(droplevels(d[[v]])) else as.character(sort(unique(stats::na.omit(d[[v]]))))
    paste0(v, " (valores: ", paste(utils::head(vals, 6), collapse = ", "), ")")
  }, "")
  list(opciones = vacias, detalle = unname(detalle))
}

# Nombre de un conjunto en pantalla; dentro de Explorar sigue la opción «Nombres de las variables» (ver var_label)
# y el conjunto se llama m.nombre, como en las listas.
mr_label <- function(set) {
  modo <- getOption("caring.nombres")
  if (!is.null(modo)) return(nombre_mostrado(paste0("m.", set$name), set$label, modo))
  if (nzchar(set$label %||% "")) set$label else set$name
}

# Conjuntos ocultos --------------------------------------------------------------------------------
# Un conjunto se oculta por sí mismo (set$hidden), no por sus variables: lo normal es ocultar las
# dicotomías sueltas y dejar visible el conjunto. Oculto sigue en los datos, pero no se ofrece en
# Explorar ni en Redes (como las variables ocultas).
mr_is_hidden <- function(set) isTRUE(set$hidden)

# Los conjuntos que se ofrecen en los análisis: todos menos los ocultos.
mr_shown_sets <- function(d) Filter(Negate(mr_is_hidden), mrsets(d))

# Paso mrset_hide: s$name es el conjunto y s$hidden si queda oculto (TRUE) o a la vista (FALSE).
mr_set_hide <- function(d, s) {
  sets <- mrsets(d)
  if (is.null(sets[[s$name]])) stop("No existe el conjunto «", s$name, "».")
  sets[[s$name]]$hidden <- if (isTRUE(s$hidden)) TRUE
  attr(d, "mrsets") <- sets
  d
}

# Valida y guarda un conjunto en los datos (lo usa apply_step).
mr_add <- function(d, s) {
  if (is.null(s$name) || !grepl("^[[:alpha:]][[:alnum:]_.]*$", s$name)) {
    stop("El nombre del conjunto no es válido: usa letras, números, _ o . y empieza por una letra.")
  }
  if (!s$type %in% mr_types) stop("Tipo de conjunto desconocido.")
  vars <- unlist(s$vars)
  if (!length(vars)) stop("Elige las variables del conjunto.")
  for (v in vars) need_var(d, v)
  if (s$type %in% c("dicotomias", "categorias") && length(vars) < 2) stop("Un conjunto necesita al menos dos variables.")
  if (s$type == "texto" && length(vars) != 1) stop("En un conjunto de texto se elige una sola variable.")
  values <- NULL
  if (s$type == "dicotomias") {
    if (is.null(s$value) || !nzchar(as.character(s$value))) stop("Indica qué valor cuenta como «marcado» (por ejemplo, Sí o 1).")
    values <- mr_equivalent_values(d, vars, as.character(s$value))
    hit <- vapply(vars, function(v) any(as.character(d[[v]]) %in% values, na.rm = TRUE), logical(1))
    if (!any(hit)) stop("Ninguna de las variables tiene el valor «", s$value, "».")
  }
  sets <- mrsets(d)
  sets[[s$name]] <- list(name = s$name, label = s$label %||% "", type = s$type, vars = vars,
                         value = if (s$type == "dicotomias") as.character(s$value), values = values,
                         sep = if (s$type == "texto") (s$sep %||% ";"))
  attr(d, "mrsets") <- sets
  d
}

# Mantiene los conjuntos al cambiar nombres o eliminar variables.
mr_rename_var <- function(d, from, to) {
  sets <- mrsets(d)
  for (k in names(sets)) sets[[k]]$vars[sets[[k]]$vars == from] <- to
  attr(d, "mrsets") <- if (length(sets)) sets
  d
}

mr_drop_vars <- function(d, vars) {
  sets <- mrsets(d)
  for (k in names(sets)) {
    sets[[k]]$vars <- setdiff(sets[[k]]$vars, vars)
    min_v <- if (sets[[k]]$type == "texto") 1 else 2
    if (length(sets[[k]]$vars) < min_v) sets[[k]] <- NULL
  }
  attr(d, "mrsets") <- if (length(sets)) sets
  d
}

# Tabla de incidencias (0/1): una columna por opción, una fila por caso.
# Los casos sin ninguna respuesta válida en el conjunto quedan como NA.
mr_incidences <- function(d, set) {
  vars <- set$vars
  if (set$type == "dicotomias") {
    marcado <- set$values %||% mr_equivalent_values(d, vars, set$value)
    m <- vapply(vars, function(v) {
      x <- as.character(d[[v]])
      ifelse(is.na(x), NA_integer_, as.integer(x %in% marcado))
    }, integer(nrow(d)))
    m <- matrix(m, nrow = nrow(d))
    colnames(m) <- mr_option_names(d, vars)
    all_na <- rowSums(!is.na(m)) == 0
    m[is.na(m)] <- 0L
    m[all_na, ] <- NA
  } else if (set$type == "categorias") {
    vals <- lapply(vars, function(v) as.character(d[[v]]))
    opts <- unique(unlist(lapply(vars, function(v) if (is.factor(d[[v]])) levels(d[[v]]) else sort(unique(stats::na.omit(as.character(d[[v]])))))))
    m <- vapply(opts, function(o) as.integer(Reduce(`|`, lapply(vals, function(x) !is.na(x) & x == o))), integer(nrow(d)))
    m <- matrix(m, nrow = nrow(d)); colnames(m) <- opts
    all_na <- Reduce(`&`, lapply(vals, is.na))
    m[all_na, ] <- NA
  } else {
    x <- as.character(d[[vars[1]]])
    parts <- lapply(strsplit(ifelse(is.na(x), "", x), set$sep %||% ";", fixed = TRUE), function(p) unique(trimws(p[nzchar(trimws(p))])))
    opts <- sort(unique(unlist(parts)))
    m <- t(vapply(parts, function(p) as.integer(opts %in% p), integer(length(opts))))
    if (length(opts) == 1) m <- t(m)
    colnames(m) <- opts
    m[is.na(x), ] <- NA
  }
  mr_apply_edit(mr_apply_merge(as.data.frame(m, check.names = FALSE), set$merge), set)
}

#' Tabla 0/1 de un conjunto de respuesta múltiple, como la calcula caring2.
#'
#' Una columna por opción y una fila por caso (NA si el caso no contestó a ninguna).
#' La usa el script de R que genera caring2.
#' @param datos data.frame leído con read_any()
#' @param tipo "dicotomias", "categorias" o "texto"
#' @param variables variables del conjunto
#' @param valor en las dicotomías, el valor que cuenta como marcado
#' @param sep en las de texto, el separador de las opciones
#' @export
conjunto_respuesta_multiple <- function(datos, tipo, variables, valor = NULL, sep = ";") {
  mr_incidences(datos, list(type = tipo, vars = variables, value = valor, sep = sep))
}

# Opciones juntadas ------------------------------------------------------------------------------
# set$merge: lista de list(name, from). Cada grupo sustituye a las opciones de `from` por
# una sola, `name`, que vale 1 si el caso marcó cualquiera de ellas. Va en el sitio de
# la primera que junta. `name` puede ser el de una de ellas o uno nuevo, y con una sola
# opción en `from` sirve para cambiarle el nombre. Las que ya no existen se ignoran.
mr_apply_merge <- function(m, merge) {
  for (g in merge %||% list()) {
    src <- intersect(unlist(g$from), names(m))
    if (!length(src)) next
    nueva <- do.call(pmax, c(unname(as.list(m[src])), na.rm = TRUE))
    pos <- min(match(src, names(m)))
    resto <- m[setdiff(names(m), src)]
    antes <- seq_len(pos - 1)
    m <- cbind(resto[antes], stats::setNames(data.frame(nueva), g$name), resto[setdiff(seq_along(resto), antes)])
  }
  m
}

# El conjunto tal como sale de las variables: sin juntar opciones, ni cambiar nombres ni orden.
mr_raw_set <- function(set) { set$merge <- NULL; set$relabel <- NULL; set$order <- NULL; set }

# Opciones de un conjunto antes de juntar nada
mr_raw_options <- function(d, set) names(mr_incidences(d, mr_raw_set(set)))

# Comprueba y normaliza las uniones de un conjunto (lo usa el paso mrset_merge).
mr_merge_check <- function(d, set, merge) {
  opts <- mr_raw_options(d, set)
  out <- list()
  usadas <- character()
  for (g in merge %||% list()) {
    from <- unique(as.character(unlist(g$from)))
    if (!length(from)) next
    nm <- trimws(g$name %||% "")
    if (!nzchar(nm)) nm <- from[1]
    falta <- setdiff(from, opts)
    if (length(falta)) stop("El conjunto «", set$name, "» no tiene la opción «", falta[1], "».")
    rep <- intersect(from, usadas)
    if (length(rep)) stop("La opción «", rep[1], "» está en dos grupos.")
    usadas <- c(usadas, from)
    out[[length(out) + 1]] <- list(name = nm, from = from)
  }
  nombres <- vapply(out, `[[`, "", "name")
  if (anyDuplicated(nombres)) stop("Dos opciones nuevas se llaman igual: «", nombres[duplicated(nombres)][1], "».")
  # Un grupo no puede llamarse como una opción que junta otro grupo: al aplicarlos en
  # orden, el segundo cogería la opción nueva del primero en vez de la original.
  for (g in out) {
    if (g$name %in% usadas && !g$name %in% g$from) {
      stop("La opción nueva «", g$name, "» se llama como una de las que junta otro grupo: ponle otro nombre.")
    }
  }
  choca <- intersect(nombres, setdiff(opts, usadas))
  if (length(choca)) stop("Ya hay una opción «", choca[1], "» que no estás juntando: ponle otro nombre o júntala también.")
  out
}

mr_set_merge <- function(d, s) {
  sets <- mrsets(d)
  if (is.null(sets[[s$name]])) stop("No existe el conjunto «", s$name, "».")
  m <- mr_merge_check(d, sets[[s$name]], s$merge)
  sets[[s$name]]$merge <- if (length(m)) m
  attr(d, "mrsets") <- sets
  d
}

# Sugerencias: grupos de variables con el mismo prefijo y las mismas categorías.
mr_suggest <- function(d) {
  usadas <- unlist(lapply(mrsets(d), `[[`, "vars"))
  cand <- setdiff(names(d)[vapply(d, function(x) is.factor(x) || is.numeric(x), logical(1))], usadas)
  pref <- sub("([_.]?[0-9]+|_[[:alpha:]][[:alnum:]]*)$", "", cand)
  pref[pref == cand] <- NA
  out <- list()
  for (p in unique(stats::na.omit(pref))) {
    vs <- cand[!is.na(pref) & pref == p]
    if (length(vs) < 2) next
    niveles <- lapply(vs, function(v) {
      x <- d[[v]]
      if (is.factor(x)) levels(x) else sort(unique(stats::na.omit(x)))
    })
    if (!all(vapply(niveles, identical, logical(1), niveles[[1]]))) next
    lv <- as.character(niveles[[1]])
    if (length(lv) == 2) {
      marcado <- c("Sí", "Si", "sí", "si", "1", "Mencionado", "Marcado", "Seleccionado", "Yes", "TRUE", "Mencionada")
      value <- lv[lv %in% marcado][1]
      if (is.na(value)) value <- lv[1]
      out[[length(out) + 1]] <- list(name = make.names(p), type = "dicotomias", vars = vs, value = value)
    } else if (length(lv) > 2 && length(lv) <= 60 && all(vapply(vs, function(v) is.factor(d[[v]]), logical(1)))) {
      out[[length(out) + 1]] <- list(name = make.names(p), type = "categorias", vars = vs)
    }
  }
  out
}

# Editar etiquetas y orden ------------------------------------------------------------------------
# Se aplica después de juntar opciones. En el conjunto (attr "mrsets") queda:
#   set$label    etiqueta general del conjunto (la pregunta)
#   set$relabel  lista nombrada: opción (tal como queda tras juntar) → etiqueta nueva
#   set$order    las opciones, con sus etiquetas nuevas, en el orden en que se quieren ver
# Lo que ya no existe (porque se cambió lo juntado) se ignora, y una etiqueta que chocaría con
# la de otra opción no se aplica, para que un cambio posterior no rompa el análisis.

# Opciones del conjunto una vez juntadas, antes de cambiarles el nombre y el orden.
mr_edit_options <- function(d, set) {
  set$relabel <- NULL; set$order <- NULL
  names(mr_incidences(d, set))
}

mr_apply_edit <- function(m, set) {
  rl <- unlist(set$relabel)
  if (length(rl)) {
    for (k in names(rl)) {
      i <- match(k, names(m)); nuevo <- trimws(as.character(rl[[k]]))
      if (is.na(i) || !nzchar(nuevo) || identical(nuevo, k)) next
      if (nuevo %in% names(m)) next                    # chocaría con otra opción: no se aplica
      names(m)[i] <- nuevo
    }
  }
  ord <- intersect(as.character(unlist(set$order)), names(m))
  if (length(ord)) m <- m[c(ord, setdiff(names(m), ord))]
  m
}

# Comprueba y normaliza una edición (la usa el paso mrset_edit). Devuelve label, relabel y order.
mr_edit_check <- function(d, set, s) {
  opts <- mr_edit_options(d, set)
  rl <- unlist(s$relabel)
  nuevo <- character()
  for (k in names(rl)) {
    if (!k %in% opts) next                    # ya no existe (se cambió lo juntado): se ignora
    n <- trimws(as.character(rl[[k]]))
    if (nzchar(n) && !identical(n, k)) nuevo[k] <- n
  }
  final <- opts; final[match(names(nuevo), opts)] <- unname(nuevo)
  if (anyDuplicated(final)) stop("Dos opciones se llamarían igual: «", final[duplicated(final)][1], "». Ponles nombres distintos.")
  ord <- unique(intersect(as.character(unlist(s$order)), final))
  if (identical(c(ord, setdiff(final, ord)), final)) ord <- character()       # el orden de siempre
  list(label = if (!is.null(s$label)) trimws(as.character(s$label)), relabel = as.list(nuevo), order = as.list(ord))
}

# Aplica una edición a un conjunto de los datos (lo usa apply_step).
mr_set_edit <- function(d, s) {
  sets <- mrsets(d)
  set <- sets[[s$name]]
  if (is.null(set)) stop("No existe el conjunto «", s$name, "».")
  e <- mr_edit_check(d, set, s)
  if (!is.null(e$label)) set$label <- e$label
  set$relabel <- if (length(e$relabel)) e$relabel
  set$order <- if (length(e$order)) e$order
  sets[[s$name]] <- set
  attr(d, "mrsets") <- sets
  d
}

# Frecuencias de un conjunto: % de casos y % de respuestas.
mr_freq <-function(d, set, w = rep(1, nrow(d))) {
  m <- mr_incidences(d, set)
  ok <- stats::complete.cases(m)
  m <- m[ok, , drop = FALSE]; ww <- w[ok]
  n_resp <- colSums(m * ww)
  casos <- sum(ww)
  data.frame(opcion = names(m), n = n_resp, pct_casos = n_resp / casos, pct_resp = n_resp / sum(n_resp),
             stringsAsFactors = FALSE, check.names = FALSE) |>
    structure(casos = casos, respuestas = sum(n_resp), sin_respuesta = sum(w[!ok]))
}
