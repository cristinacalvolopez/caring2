# Historial de operaciones sobre los datos ("receta") ------------------------------
# Cada operación es una lista list(op = "...", ...). Los datos originales nunca se
# modifican: los datos de trabajo = apply_recipe(original, receta). Así se puede
# deshacer, repetir sobre datos nuevos y exportar un script de R.

#' Aplica una receta (lista de pasos) a un data.frame.
#' @export
apply_recipe <- function(d, recipe, dir = NULL) {
  for (s in recipe) {
    if (isTRUE(s$off)) next                               # paso desactivado en el historial: sigue ahí, pero no se aplica
    antes <- lapply(stats::setNames(nm = names(meta_ops)), function(a) attr(d, a, exact = TRUE))
    d <- apply_step(d, s, dir)
    # los conjuntos, los grupos y las ocultas viajan con los datos en todos los pasos,
    # salvo en los que los cambian a propósito
    for (a in names(meta_ops)) {
      if (is.null(attr(d, a, exact = TRUE)) && !is.null(antes[[a]]) && !s$op %in% meta_ops[[a]]) attr(d, a) <- antes[[a]]
    }
  }
  d
}

# Atributos de los datos que no son variables y pasos que los cambian
meta_ops <- list(
  mrsets  = c("mrset", "mrset_drop", "mrset_merge", "mrset_edit", "mrset_hide", "mrset_opciones", "drop", "rename", "rename_many"),
  vgroups = c("vgroups", "drop", "rename", "rename_many"),
  hidden  = c("hidden", "drop", "rename", "rename_many"))

need_var <- function(d, v) {
  if (is.null(v) || !v %in% names(d)) stop(t_("La variable '%s' no existe.", v))
}

valid_new_name <- function(d, to, allow = NULL) {
  if (is.null(to) || !nzchar(to)) stop(t_("Falta el nombre de la variable."))
  if (!grepl("^[[:alpha:]][[:alnum:]_.]*$", to)) {
    stop(t_("El nombre '%s' no es válido: usa letras, números, _ o . y empieza por una letra.", to))
  }
  if (to %in% setdiff(names(d), allow)) stop(t_("Ya existe una variable llamada '%s'.", to))
}

keep_label <- function(new, old, label = NULL) {
  l <- label %||% attr(old, "label", exact = TRUE)
  if (!is.null(l)) attr(new, "label") <- l
  new
}

# Tipos de paso que existen (los de apply_step): un archivo de pasos solo puede traer estos
ops_receta <- c("aggregate", "append", "catlabels", "cis", "compute", "cut", "dedupe", "drop", "filter", "hidden", "index", "join",
                "label", "labels", "levels", "levels_copy", "lump", "missing", "missing_many", "mrset", "mrset_drop", "mrset_edit",
                "mrset_hide", "mrset_merge", "mrset_opciones", "na_label", "na_label_many", "order", "recode", "recode_many",
                "rename", "rename_many", "reverse", "scores", "type", "type_many", "vgroups", "weights")

# rselect() para el script de R: los casos son los de `datos` y las categorías, las del paso
codigo_rselect <- function(niveles = NULL) {
  f <- utils::removeSource(rselect)
  formals(f)$casos <- quote(nrow(datos))
  formals(f)$niveles <- niveles_rselect(niveles)
  paste0("rselect <- ", paste(deparse(f), collapse = "\n"))
}

# Objetivos de un paso de pesos, comprobados: las variables existen y las categorías están en los datos
objetivos_pesos <- function(d, objetivos) {
  if (!length(objetivos)) stop(t_("Elige al menos una variable de ajuste."))
  lapply(objetivos, function(o) {
    vars <- unlist(o$vars); for (v in vars) need_var(d, v)
    p <- unlist(o$p)
    if (!length(p) || any(is.na(p) | p < 0) || sum(p) <= 0) stop(t_("Revisa los porcentajes de %s.", paste(vars, collapse = " × ")))
    hay <- unique(stats::na.omit(clave_grupo(d, vars)))
    falta <- setdiff(names(p)[p > 0], hay)
    if (length(falta)) stop(t_("En %s no hay casos de: %s.", paste(vars, collapse = " × "), paste(utils::head(falta, 4), collapse = ", ")))
    list(vars = vars, p = p)
  })
}

# dir: carpeta del proyecto (solo la necesitan los pasos que unen otro archivo).
apply_step <- function(d, s, dir = NULL) {
  switch(s$op,
    dedupe = dedupe_rows(d, s$by),
    scores = aplicar_puntuaciones(d, s),
    reverse = {
      for (v in s$vars) {
        need_var(d, v)
        to <- if (isTRUE(s$replace)) v else paste0(v, s$suffix %||% "_inv")
        if (!isTRUE(s$replace)) valid_new_name(d, to)
        lim <- s$limits[[v]]
        d[[to]] <- keep_label(reverse_var(d[[v]], lim$min, lim$max), d[[v]],
                              if (!isTRUE(s$replace)) paste(var_label(d, v), "(invertida)"))
      }
      d
    },
    recode_many = {
      for (v in s$vars) {
        d <- apply_step(d, list(op = "recode", var = v, to = paste0(v, s$suffix %||% "_r"), groups = s$groups,
                                others = s$others %||% "na", label = var_label(d, v)))
      }
      d
    },
    weights = {
      valid_new_name(d, s$to, allow = if (isTRUE(s$replace)) s$to)
      obj <- objetivos_pesos(d, s$objetivos)
      if (!is.null(s$inicial)) need_var(d, s$inicial)
      w <- calcular_pesos(d, obj, inicial = if (!is.null(s$inicial)) d[[s$inicial]], recorte = unlist(s$recorte), total = s$total)
      attr(w, "label") <- if (nzchar(s$label %||% "")) s$label else t_("Peso")
      d[[s$to]] <- w
      d
    },
    aggregate = {
      valid_new_name(d, s$to)
      for (v in c(s$var, unlist(s$by), s$peso)) need_var(d, v)
      if (identical(s$stat, "pct")) {
        if (!is.factor(d[[s$var]]) || !all(unlist(s$categoria) %in% levels(d[[s$var]])))
          stop(t_("La categoría «%s» no está en %s.", paste(unlist(s$categoria), collapse = ", "), s$var))
      } else if (!identical(s$stat, "n") && !is.numeric(d[[s$var]])) stop(t_("%s no es numérica: elige el número de casos o el %% de una categoría.", s$var))
      x <- por_grupos(d, s$var, unlist(s$by), s$stat, unlist(s$categoria), s$peso)
      attr(x, "label") <- if (nzchar(s$label %||% "")) s$label else paste(s$stat, s$var, "/", paste(unlist(s$by), collapse = " × "))
      d[[s$to]] <- x
      d
    },
    lump = {
      for (v in names(s$raras)) {
        need_var(d, v)
        if (!is.factor(d[[v]])) stop(t_("%s no es categórica.", v))
        raras <- unlist(s$raras[[v]])
        if (!all(raras %in% levels(d[[v]]))) stop(t_("%s no tiene las categorías %s.", v, paste(setdiff(raras, levels(d[[v]])), collapse = ", ")))
        to <- if (isTRUE(s$replace)) v else paste0(v, s$suffix %||% "_otras")
        if (!isTRUE(s$replace)) valid_new_name(d, to)
        d[[to]] <- keep_label(agrupar_raras(d[[v]], raras, s$otras %||% "Otras"), d[[v]])
      }
      d
    },
    levels_copy = {
      need_var(d, s$from)
      if (!is.factor(d[[s$from]])) stop(t_("%s no es categórica.", s$from))
      for (v in unlist(s$vars)) {
        need_var(d, v)
        x <- if (is.factor(d[[v]])) copiar_categorias(d[[v]], d[[s$from]])
        if (is.null(x)) stop(t_("%s no tiene las mismas categorías (ni los mismos códigos) que %s.", v, s$from))
        d[[v]] <- keep_label(x, d[[v]])
      }
      d
    },
    index = {
      valid_new_name(d, s$to)
      if (length(s$vars) < 2) stop(t_("Un índice necesita al menos dos variables."))
      x <- build_index(d, s$vars, s$method %||% "mean", s$min_valid, unlist(s$reversed), isTRUE(s$rescale), unlist(s$count))
      attr(x, "label") <- if (nzchar(s$label %||% "")) s$label else paste("Índice:", paste(s$vars, collapse = ", "))
      d[[s$to]] <- x
      d
    },
    append = {
      b <- read_annex(dir, s$file)
      bind_cases(d, b, origin = s$origin, origin_labels = c(s$labels %||% c("Original", "Añadido")))
    },
    join = {
      b <- read_annex(dir, s$file)
      join_vars(d, b, s$by, s$by_other %||% s$by, s$vars)
    },
    rename = {
      need_var(d, s$var); valid_new_name(d, s$to, allow = s$var)
      names(d)[names(d) == s$var] <- s$to
      meta_rename(d, stats::setNames(s$to, s$var))
    },
    rename_many = rename_many(d, s$map),
    order = order_vars(d, s$vars),
    vgroups = vg_set(d, s),
    hidden = hidden_set(d, s),
    mrset = mr_add(d, s),
    mrset_merge = mr_set_merge(d, s),
    mrset_edit = mr_set_edit(d, s),
    mrset_hide = mr_set_hide(d, s),
    mrset_opciones = mr_set_opciones(d, s),
    mrset_drop = {
      sets <- mrsets(d)
      if (is.null(sets[[s$name]])) stop(t_("No existe el conjunto «%s».", s$name))
      sets[[s$name]] <- NULL
      attr(d, "mrsets") <- if (length(sets)) sets
      d
    },
    label = {
      need_var(d, s$var)
      attr(d[[s$var]], "label") <- s$label
      d
    },
    labels = {
      for (v in names(s$labels)) {
        need_var(d, v)
        attr(d[[v]], "label") <- as.character(s$labels[[v]])
      }
      d
    },
    catlabels = {
      need_var(d, s$var)
      x <- d[[s$var]]
      if (!is.factor(x)) stop(t_("Solo se pueden cambiar las etiquetas de categorías en variables categóricas."))
      map <- unlist(s$map)
      if (!length(map) || !all(names(map) %in% levels(x))) stop(t_("Alguna categoría no existe en %s.", s$var))
      map <- trimws(map)
      if (any(!nzchar(map))) stop(t_("Las etiquetas de categoría no pueden quedar vacías."))
      lab <- attr(x, "label", exact = TRUE); codes <- attr(x, "codes", exact = TRUE)
      lv <- levels(x)
      lv[match(names(map), lv)] <- map
      levels(x) <- lv                      # dos categorías con la misma etiqueta se unen
      if (length(codes)) {
        hit <- names(codes) %in% names(map)
        names(codes)[hit] <- map[names(codes)[hit]]
        attr(x, "codes") <- codes
      }
      if (!is.null(lab)) attr(x, "label") <- lab
      d[[s$var]] <- x
      d
    },
    recode = {
      need_var(d, s$var); valid_new_name(d, s$to, allow = if (isTRUE(s$replace)) s$var)
      x <- as.character(d[[s$var]])
      out <- rep(NA_character_, length(x))
      for (g in s$groups) out[x %in% g$from] <- g$name
      if (identical(s$others, "keep")) out[is.na(out) & !is.na(x)] <- x[is.na(out) & !is.na(x)]
      orig_lv <- if (is.factor(d[[s$var]])) levels(d[[s$var]]) else sort(unique(stats::na.omit(x)))
      lv <- unique(c(vapply(s$groups, `[[`, "", "name"),
                     if (identical(s$others, "keep")) setdiff(orig_lv, unlist(lapply(s$groups, `[[`, "from")))))
      new <- factor(out, levels = lv, ordered = is.ordered(d[[s$var]]))
      d[[s$to]] <- keep_label(new, d[[s$var]], s$label)
      d
    },
    cut = {
      need_var(d, s$var); valid_new_name(d, s$to)
      x <- d[[s$var]]
      if (!is.numeric(x)) stop(t_("Solo se pueden agrupar en tramos variables numéricas."))
      br <- sort(unique(c(-Inf, as.numeric(s$breaks), Inf)))
      labs <- s$labels
      if (is.null(labs) || length(labs) != length(br) - 1) labs <- tramo_labels(br)
      new <- cut(x, breaks = br, labels = labs, right = FALSE, ordered_result = TRUE)
      d[[s$to]] <- keep_label(new, x, s$label)
      d
    },
    missing = {
      need_var(d, s$var)
      x <- d[[s$var]]
      if (is.factor(x)) {
        lab <- attr(x, "label", exact = TRUE); codes <- attr(x, "codes", exact = TRUE)
        x[as.character(x) %in% s$values] <- NA
        # droplevels() sin «exclude»: con exclude = valores, R deja NA como una categoría más
        # y los perdidos salían en Explorar como una categoría «NA» en vez de como perdidos.
        x <- droplevels(x)
        if (!is.null(lab)) attr(x, "label") <- lab
        if (length(codes)) {
          codes <- codes[names(codes) %in% levels(x)]
          if (length(codes)) attr(x, "codes") <- codes
        }
      } else {
        x[x %in% as.numeric(s$values)] <- NA
      }
      d[[s$var]] <- x
      d
    },
    na_label = {
      # los perdidos (NA) de una variable categórica pasan a ser una categoría con nombre
      # propio (NS/NC…), de modo que salgan en las tablas. Si ya existe una categoría con ese
      # nombre, se unen. Una escala ordinal con «NS/NC» al final dejaría de tener sentido,
      # así que el resultado no es ordinal.
      need_var(d, s$var)
      x <- d[[s$var]]
      if (!is.factor(x)) stop(t_("Solo se puede dar nombre a los perdidos de variables categóricas: cambia antes el tipo de «%s».", s$var))
      nombre <- trimws(as.character(s$label %||% ""))
      if (!nzchar(nombre)) stop(t_("Falta el nombre de la categoría para los perdidos."))
      if (!anyNA(x)) return(d)             # sin perdidos no se crea una categoría vacía
      lab <- attr(x, "label", exact = TRUE); codes <- attr(x, "codes", exact = TRUE)
      ch <- as.character(x); ch[is.na(ch)] <- nombre
      new <- factor(ch, levels = union(levels(x), nombre))
      if (!is.null(lab)) attr(new, "label") <- lab
      if (length(codes)) attr(new, "codes") <- codes
      d[[s$var]] <- new
      d
    },
    na_label_many = {
      # lo mismo en varias variables: las que no son categóricas se dejan como están
      for (v in s$vars) need_var(d, v)
      for (v in s$vars) {
        if (is.factor(d[[v]])) d <- apply_step(d, list(op = "na_label", var = v, label = s$label))
      }
      d
    },
    missing_many = {
      # los mismos valores perdidos en varias variables: las categorías (levels) se aplican a
      # las categóricas y los códigos (codes) a las numéricas
      for (v in s$vars) need_var(d, v)
      for (v in s$vars) {
        vals <- if (is.factor(d[[v]])) unlist(s$levels) else if (is.numeric(d[[v]])) unlist(s$codes)
        if (length(vals)) d <- apply_step(d, list(op = "missing", var = v, values = vals))
      }
      d
    },
    type = {
      need_var(d, s$var)
      d[[s$var]] <- keep_label(convert_type(d[[s$var]], s$type), d[[s$var]])
      d
    },
    type_many = {
      # el mismo tipo para varias variables a la vez (como el paso type en cada una)
      vars <- unique(as.character(unlist(s$vars)))
      if (!length(vars)) stop(t_("Elige al menos una variable."))
      for (v in vars) need_var(d, v)
      for (v in vars) d <- apply_step(d, list(op = "type", var = v, type = s$type))
      d
    },
    levels = {
      need_var(d, s$var)
      x <- d[[s$var]]
      if (!is.factor(x)) stop(t_("Solo se puede ordenar categorías en variables categóricas."))
      if (!setequal(s$levels, levels(x))) stop(t_("La lista de categorías no coincide."))
      d[[s$var]] <- keep_label(factor(as.character(x), levels = s$levels, ordered = is.ordered(x)), x)
      d
    },
    compute = {
      valid_new_name(d, s$to)
      val <- eval_safe(s$expr, d, s$niveles)
      if (length(val) == 1) val <- rep(val, nrow(d))
      if (length(val) != nrow(d)) stop(t_("La fórmula no devuelve un valor por caso."))
      if (is.logical(val)) val <- factor(val, levels = c(FALSE, TRUE), labels = c("No", "Sí"))
      if (is.character(val)) val <- factor(val)
      attr(val, "label") <- NULL          # no hereda la etiqueta de la variable de origen
      attr(val, "codes") <- NULL
      if (!is.null(s$label) && nzchar(s$label)) attr(val, "label") <- s$label
      d[[s$to]] <- val
      d
    },
    filter = {
      keep <- eval_safe(s$expr, d)
      if (!is.logical(keep) || length(keep) != nrow(d)) stop(t_("El filtro debe ser una condición (verdadero/falso) por caso."))
      keep[is.na(keep)] <- FALSE
      subset_rows(d, keep)
    },
    drop = {
      for (v in s$vars) need_var(d, v)
      keep <- lapply(stats::setNames(nm = names(meta_ops)), function(a) attr(d, a, exact = TRUE))
      out <- d[setdiff(names(d), s$vars)]
      for (a in names(keep)) attr(out, a) <- keep[[a]]
      meta_drop(out, s$vars)
    },
    cis = {
      if (is.null(dir)) stop(t_("Para armonizar las variables del CIS hace falta el archivo original del proyecto."))
      cis_armonizar(d, project_original(dir), s$estudio, isTRUE(s$partidos), s$grupos, s$rotulo)
    },
    stop(t_("Operación desconocida: %s", s$op))
  )
}

# Selecciona filas conservando las etiquetas de las variables.
subset_rows <- function(d, rows) {
  labs <- lapply(d, attr, "label", exact = TRUE)
  codes <- lapply(d, attr, "codes", exact = TRUE)
  sets <- attr(d, "mrsets", exact = TRUE)
  out <- d[rows, , drop = FALSE]
  attr(out, "mrsets") <- sets
  for (v in names(out)) {
    if (!is.null(labs[[v]])) attr(out[[v]], "label") <- labs[[v]]
    if (!is.null(codes[[v]])) attr(out[[v]], "codes") <- codes[[v]]
  }
  rownames(out) <- NULL
  out
}

tramo_labels <- function(br) {
  f <- function(x) fmt_num(x, if (all(x == round(x), na.rm = TRUE)) 0 else 2)
  vapply(seq_len(length(br) - 1), function(i) {
    a <- br[i]; b <- br[i + 1]
    if (is.infinite(a)) paste("Menos de", f(b))
    else if (is.infinite(b)) paste(f(a), "o más")
    else paste0(f(a), " a <", f(b))
  }, character(1))
}

convert_type <- function(x, type) {
  switch(type,
    "categórica" = a_categoria(x),
    "ordinal" = a_categoria(x, ordenada = TRUE),
    "numérica" = a_numero(x),
    "texto" = as.character(x),
    stop(t_("Tipo desconocido: %s", type))
  )
}
type_losses <- function(d, vars, type) {
  vars[vapply(vars, function(v) {
    new <- tryCatch(convert_type(d[[v]], type), error = function(e) NULL)
    !is.null(new) && sum(is.na(new)) > sum(is.na(d[[v]]))
  }, logical(1))]
}

# Evaluación segura de fórmulas ----------------------------------------------------
# Solo se permiten estas funciones y los nombres de las variables.

allowed_functions <- c(
  "+", "-", "*", "/", "^", "%%", "%/%", "==", "!=", "<", ">", "<=", ">=", "&", "|", "!",
  "(", "%in%", "ifelse", "is.na", "log", "log10", "log2", "exp", "sqrt", "abs", "round",
  "floor", "ceiling", "mean", "median", "sd", "min", "max", "sum", "pmin", "pmax", "c",
  "as.numeric", "as.character", "scale", "rowMeans", "rowSums", "cbind", "nchar",
  "paste", "paste0", "toupper", "tolower", "substr", "grepl", "length", "ntiles", "rselect"
)

# Grupos de (aproximadamente) el mismo número de casos: cuartiles (n = 4), quintiles (5), deciles (10)… Devuelve una
# categórica ordinal cuyas categorías llevan el número del grupo y el recorrido de sus valores: «1 (18–34)».
# Los casos con el mismo valor van siempre al mismo grupo, así que con muchos empates los grupos salen desiguales, o
# menos de los pedidos.
# `n`: el número de grupos iguales, o los percentiles (entre 0 y 1, acumulados) donde cortar: c(0.2, 0.8) da tres
# grupos con el 20%, el 60% y el 20% de los casos. `peso`: para que cada grupo reúna la misma suma de pesos. Solo usa funciones de base: su
# definición se copia tal cual en el script de R del proyecto.
ntiles <- function(x, n = 4, peso = NULL) {
  if (!is.numeric(x)) stop("ntiles() solo sirve para variables numéricas.")
  mal <- "En ntiles(), indica el número de grupos (un entero entre 2 y 100) o los percentiles de corte entre 0 y 1, como c(0.2, 0.8)."
  if (!is.numeric(n) || !length(n) || anyNA(n)) stop(mal)
  if (length(n) == 1 && n >= 2 && n <= 100 && n == round(n)) {
    probs <- seq_len(n - 1) / n
  } else if (all(n > 0 & n < 1)) {
    probs <- sort(unique(n))
  } else stop(mal)
  w <- if (is.null(peso)) rep(1, length(x)) else as.numeric(peso)
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (!any(ok)) stop("ntiles() no tiene casos con dato.")
  o <- order(x[ok])
  v <- x[ok][o]
  acumulado <- cumsum(w[ok][o]) / sum(w[ok])
  # cada corte es el primer valor que acumula esa fracción de los casos, y entra en el grupo de abajo
  cortes <- unique(vapply(probs, function(p) v[which(acumulado >= p - 1e-9)[1]], numeric(1)))
  grupo <- findInterval(x, cortes, left.open = TRUE) + 1L
  usados <- sort(unique(grupo[ok]))
  numero <- function(z) format(round(z, 2), decimal.mark = ",", trim = TRUE, scientific = FALSE, drop0trailing = TRUE)
  nombres <- vapply(seq_along(usados), function(i) {
    r <- range(x[ok & grupo %in% usados[i]])
    paste0(i, " (", numero(r[1]), if (r[2] > r[1]) paste0("\u2013", numero(r[2])), ")")
  }, "")
  factor(grupo, levels = usados, labels = nombres, ordered = TRUE)
}

# Selección al azar: con `x` entre 0 y 1, esa proporción de los casos queda como «Seleccionados»; con `x` de 1 en
# adelante, exactamente `x` casos. El resto, «Omitidos». Con la misma `semilla` sale siempre la misma selección (al
# rehacer el proyecto y en el script de R), y no se altera el azar de la sesión. Solo usa funciones de base: su
# definición se copia en el script de R del proyecto.
# `casos`: cuántos hay. `niveles`: los nombres de las dos categorías.
rselect <- function(x = 0.5, semilla = 2020, casos, niveles = c("Seleccionados", "Omitidos")) {
  mal <- "En rselect(), indica la proporción de casos (entre 0 y 1) o cuántos casos (un entero), como rselect(0.5) o rselect(100)."
  if (!is.numeric(x) || length(x) != 1 || is.na(x) || x <= 0 || (x >= 1 && x != round(x))) stop(mal)
  if (!is.numeric(semilla) || length(semilla) != 1 || is.na(semilla)) stop("En rselect(), la semilla es un número, como rselect(0.5, 7).")
  n <- if (x < 1) round(x * casos) else x
  if (n > casos) stop("En rselect(), se piden más casos de los que hay.")
  antes <- if (exists(".Random.seed", globalenv(), inherits = FALSE)) get(".Random.seed", globalenv())
  on.exit(if (is.null(antes)) rm(".Random.seed", envir = globalenv()) else assign(".Random.seed", antes, envir = globalenv()))
  set.seed(semilla, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  elegido <- logical(casos)
  elegido[sample.int(casos, n)] <- TRUE
  factor(ifelse(elegido, niveles[1], niveles[2]), levels = niveles)
}

# ¿La fórmula hace una selección al azar? Entonces el paso guarda los nombres de las categorías en el idioma de
# quien lo crea (`niveles`), para que no cambien al abrir el proyecto en otro
usa_rselect <- function(expr) grepl("\\brselect\\s*\\(", expr %||% "")
niveles_rselect <- function(niveles = NULL) as.character(unlist(niveles %||% t_(c("Seleccionados", "Omitidos"))))

check_expr <- function(e, vars) {
  if (is.call(e)) {
    fn <- e[[1]]
    if (!is.name(fn) || !as.character(fn) %in% allowed_functions) {
      stop(t_("Función no permitida en la fórmula: %s", deparse(fn)[1]))
    }
    for (a in as.list(e)[-1]) if (!missing(a)) check_expr(a, vars)
  } else if (is.name(e)) {
    nm <- as.character(e)
    if (!nm %in% c(vars, "TRUE", "FALSE", "NA", "T", "F")) stop(t_("No existe la variable '%s'.", nm))
  } else if (!is.atomic(e)) {
    stop(t_("Expresión no permitida."))
  }
  invisible(TRUE)
}

eval_safe <- function(expr, d, niveles = NULL) {
  e <- tryCatch(str2lang(expr), error = function(err) stop(t_("La fórmula no se entiende: revisa paréntesis y comillas.")))
  check_expr(e, names(d))
  # Las categóricas entran como texto; las ordinales recuerdan además el orden de sus categorías, para que
  # «mayor» y «menor» lo sigan (y no el alfabético), igual que en el script de R
  env <- list2env(lapply(d, function(x) {
    if (is.ordered(x)) structure(as.character(x), niveles = levels(x)) else if (is.factor(x)) as.character(x) else x
  }), parent = baseenv())
  for (op in c("<", ">", "<=", ">=")) assign(op, comparar_ordinales(op), envir = env)
  args_named <- function(f) function(..., na.rm = TRUE) f(..., na.rm = na.rm)
  env$mean <- args_named(base::mean); env$median <- args_named(stats::median)
  env$sd <- args_named(stats::sd); env$sum <- args_named(base::sum)
  env$min <- args_named(base::min); env$max <- args_named(base::max)
  env$ntiles <- ntiles
  env$rselect <- function(x = 0.5, semilla = 2020) rselect(x, semilla, casos = nrow(d), niveles = niveles_rselect(niveles))
  r <- eval(e, env)
  if (!is.null(attr(r, "niveles"))) attr(r, "niveles") <- NULL
  r
}

# `<`, `>`, `<=` y `>=`: si alguno de los lados es una ordinal, se compara la posición de las categorías
comparar_ordinales <- function(op) {
  f <- get(op, baseenv())
  function(a, b) {
    niv <- attr(a, "niveles") %||% attr(b, "niveles")
    if (is.null(niv)) return(f(a, b))
    posicion <- function(x) {
      propios <- attr(x, "niveles")
      if (!is.null(propios) && !identical(propios, niv)) stop(t_("Las dos variables ordinales no tienen las mismas categorías."))
      y <- as.character(x); k <- match(y, niv)
      mal <- y[!is.na(y) & is.na(k)]
      if (length(mal)) stop(t_("«%s» no es una categoría de la variable ordinal.", mal[1]))
      k
    }
    f(posicion(a), posicion(b))
  }
}

# Recuperar valores marcados como perdidos -------------------------------------------------
# Los datos originales no se tocan: un valor «perdido» es solo un paso del historial. Para
# recuperarlo se quita ese valor del paso (o el paso entero si no queda ninguno).

# Nombre que tenía la variable `var` (su nombre actual) antes de cada paso de la receta,
# por si se renombró después de marcar los perdidos.
names_before <- function(recipe, var) {
  recipe <- Filter(function(s) !isTRUE(s$off), recipe)
  nm <- character(length(recipe)); cur <- var
  for (i in rev(seq_along(recipe))) {
    s <- recipe[[i]]
    if (identical(s$op, "rename") && identical(s$to, cur)) cur <- s$var
    else if (identical(s$op, "rename_many")) {
      m <- unlist(s$map); k <- match(cur, unname(m))
      if (!is.na(k)) cur <- names(m)[k]
    }
    nm[i] <- cur
  }
  nm
}

# Valores que el historial marca como perdidos en la variable `var` (como texto).
# es_factor: si ahora es categórica (en los pasos para varias variables, las categorías
# van a las categóricas y los códigos a las numéricas).
missing_marked <- function(recipe, var, es_factor) {
  recipe <- Filter(function(s) !isTRUE(s$off), recipe)
  nm <- names_before(recipe, var); out <- character()
  for (i in seq_along(recipe)) {
    s <- recipe[[i]]
    if (identical(s$op, "missing") && identical(s$var, nm[i])) out <- c(out, as.character(unlist(s$values)))
    else if (identical(s$op, "missing_many") && nm[i] %in% unlist(s$vars))
      out <- c(out, as.character(unlist(if (es_factor) s$levels else s$codes)))
  }
  unique(out)
}

# Receta nueva en la que `values` (texto) dejan de ser perdidos en `var`.
missing_restore <- function(recipe, var, values, es_factor) {
  values <- as.character(values)
  quitar <- function(v) { v <- unlist(v); v[!as.character(v) %in% values] }
  nm <- names_before(recipe, var); out <- list()
  for (i in seq_along(recipe)) {
    s <- recipe[[i]]
    if (identical(s$op, "missing") && identical(s$var, nm[i])) {
      resto <- quitar(s$values)
      if (length(resto)) { s$values <- resto; out <- c(out, list(s)) }
    } else if (identical(s$op, "missing_many") && nm[i] %in% unlist(s$vars)) {
      clave <- if (es_factor) "levels" else "codes"
      resto <- quitar(s[[clave]])
      if (length(resto) == length(unlist(s[[clave]]))) { out <- c(out, list(s)); next }
      # esta variable sale del paso común y conserva los perdidos que no se recuperan
      otras <- setdiff(unlist(s$vars), nm[i])
      if (length(otras)) { s$vars <- otras; out <- c(out, list(s)) }
      if (length(resto)) out <- c(out, list(list(op = "missing", var = nm[i], values = resto)))
    } else out <- c(out, list(s))
  }
  out
}

# Descripción y código ---------------------------------------------------------------

# Cómo se ordenaron las variables (se guarda en español en la receta)
how_txt <- function(h) {
  m <- regmatches(h, regexec("^(.*), entre (\\d+) seleccionadas$", h))[[1]]
  if (length(m)) paste0(t_(m[2]), t_(", entre %s seleccionadas", m[3])) else t_(h)
}

step_label <- function(s) {
  nv <- function(n) t_(if (n == 1) "%s variable" else "%s variables", n)
  lista <- function(v, k = 4) paste0(paste(utils::head(unlist(v), k), collapse = ", "), if (length(unlist(v)) > k) ", …")
  switch(s$op,
    rename = t_("Renombrar %s → %s", s$var, s$to),
    label = t_("Etiquetar %s: «%s»", s$var, s$label),
    dedupe = if (length(s$by)) t_("Quitar casos con %s repetido", paste(s$by, collapse = ", ")) else t_("Quitar casos repetidos"),
    reverse = paste0(t_("Invertir %s", paste(s$vars, collapse = ", ")), if (isTRUE(s$replace)) "" else paste0(" → ", paste0(s$vars, s$suffix %||% "_inv", collapse = ", "))),
    recode_many = t_("Recodificar %s (%s grupos) → %s", nv(length(s$vars)), length(s$groups), paste0(s$vars, s$suffix %||% "_r", collapse = ", ")),
    weights = t_("Calcular pesos %s (%s)", s$to, paste(vapply(s$objetivos, function(o) paste(unlist(o$vars), collapse = " × "), ""), collapse = ", ")),
    aggregate = t_("Crear %s: %s de %s por %s", s$to, t_(switch(s$stat, media = "media", mediana = "mediana", suma = "suma", minimo = "mínimo",
                   maximo = "máximo", n = "número de casos", pct = "% de categoría", s$stat)), s$var, paste(unlist(s$by), collapse = " × ")),
    lump = t_("Agrupar categorías poco frecuentes en «%s» (%s)", s$otras %||% "Otras", lista(names(s$raras))),
    levels_copy = t_("Copiar las categorías de %s a %s", s$from, lista(s$vars)),
    index = paste0(t_("Crear índice %s (%s de %s)", s$to,
                      if (identical(s$method, "count")) t_("cuenta de «%s»", paste(unlist(s$count), collapse = "», «"))
                      else t_(switch(s$method %||% "mean", sum = "suma", pomp = "de 0 a 100", z = "tipificado", "media")),
                      nv(length(s$vars))),
                   if (length(unlist(s$reversed))) t_("; invertidos: %s", paste(unlist(s$reversed), collapse = ", ")),
                   if (isTRUE(s$rescale) && !identical(s$method, "pomp")) t_("; escalas igualadas")),
    append = t_("Añadir casos de %s", s$source %||% t_("otro archivo")),
    join = t_("Añadir %s de %s (clave %s)", nv(length(s$vars)), s$source %||% t_("otro archivo"), paste(s$by, collapse = ", ")),
    labels = t_("Poner etiqueta a %s", nv(length(s$labels))),
    catlabels = t_("Cambiar etiquetas de categorías de %s (%s)", s$var, length(s$map)),
    recode = t_("Recodificar %s → %s (%s grupos)", s$var, s$to, length(s$groups)),
    cut = t_("Agrupar %s en tramos → %s", s$var, s$to),
    missing = t_("Marcar como perdido en %s: %s", s$var, paste(s$values, collapse = ", ")),
    missing_many = t_("Marcar como perdido en %s (%s): %s", nv(length(s$vars)), lista(s$vars),
                      paste(c(unlist(s$levels), unlist(s$codes)), collapse = ", ")),
    na_label = t_("Perdidos de %s → categoría «%s»", s$var, s$label),
    na_label_many = t_("Perdidos de %s (%s) → categoría «%s»", nv(length(s$vars)), lista(s$vars), s$label),
    type = t_("Cambiar %s a %s", s$var, t_(s$type)),
    type_many = t_("Cambiar %s a %s (%s)", nv(length(unlist(s$vars))), t_(s$type), lista(s$vars)),
    levels = t_("Reordenar categorías de %s", s$var),
    compute = t_("Crear %s = %s", s$to, s$expr),
    filter = if (length(s$name)) t_("Filtro «%s»: %s", s$name, s$expr) else t_("Filtrar casos: %s", s$expr),
    drop = t_("Eliminar %s", paste(s$vars, collapse = ", ")),
    mrset = paste0(t_("Conjunto de respuesta múltiple «%s» (%s, %s", s$name,
                      switch(s$type, dicotomias = t_("dicotomías"), categorias = t_("categorías"), t_("texto")),
                      nv(length(unlist(s$vars)))),
                   if (s$type == "dicotomias") paste0(", ", mr_cuenta_txt(s$value)), ")",
                   if (length(mr_opciones_txt(s))) paste0(": ", paste(mr_opciones_txt(s), collapse = ", "))),
    mrset_opciones = t_("Opciones del conjunto «%s»: %s", s$name,
                        paste(c(if (!is.null(s$value)) mr_cuenta_txt(s$value),
                                if (length(mr_opciones_txt(s))) mr_opciones_txt(s)
                                else t_("sin «Ninguno» ni «NS/NC», % sobre quienes contestan el conjunto")), collapse = ", ")),
    mrset_drop = t_("Quitar el conjunto «%s»", s$name),
    mrset_merge = if (!length(s$merge)) t_("Deshacer las opciones juntadas del conjunto «%s»", s$name) else
      t_("Juntar opciones del conjunto «%s»: %s", s$name,
         lista(vapply(s$merge, function(g) paste0("«", g$name, "» (", length(unlist(g$from)), ")"), ""))),
    mrset_edit = t_("Editar el conjunto «%s»: %s", s$name,
      paste(c(if (nzchar(s$label %||% "")) t_("etiqueta «%s»", s$label),
              if (length(s$relabel)) t_(if (length(s$relabel) == 1) "%s opción renombrada" else "%s opciones renombradas", length(s$relabel)),
              if (length(s$order)) t_("orden de las opciones")), collapse = ", ")),
    mrset_hide = t_(if (isTRUE(s$hidden)) "Ocultar el conjunto «%s»" else "Mostrar el conjunto «%s»", s$name),
    scores = t_(if (identical(s$origen, "arbol")) "Guardar del árbol de segmentación: %s" else "Guardar de la nube de puntos: %s",
                lista(vapply(s$vars, function(v) v$to, ""))),
    cis = if (isTRUE(s$partidos)) t_("Armonizar las variables sociodemográficas y de voto del CIS (estudio %s)", s$estudio)
          else t_("Armonizar las variables sociodemográficas del CIS (estudio %s)", s$estudio),
    rename_many = paste0(t_("Renombrar %s", nv(length(s$map))),
                         if (nzchar(s$pattern %||% "")) paste0(" («", s$pattern, "» → «", s$replacement %||% "", "»)")),
    order = paste0(t_("Ordenar las variables"), if (nzchar(s$how %||% "")) paste0(" (", how_txt(s$how), ")")),
    vgroups = if (!length(s$groups)) t_("Grupos de variables: ninguno") else
      t_("Grupos de variables: %s", lista(vapply(s$groups, function(g) paste0(g$name, " (", length(unlist(g$vars)), ")"), ""))),
    hidden = if (!length(s$vars)) t_("Variables ocultas: ninguna") else
      t_("Variables ocultas (%s): %s", length(s$vars), lista(s$vars, 5)),
    s$op
  )
}


q <- function(x) paste0('"', gsub('"', '\\\\"', x), '"')
qv <- function(x) paste0("c(", paste(vapply(x, q, ""), collapse = ", "), ")")
col <- function(v) paste0("datos[[", q(v), "]]")

# Código de R que convierte `x` al tipo pedido y lo guarda en `destino`: hace lo mismo que convert_type().
# Las funciones que usa el cambio de tipo, para copiarlas una vez al principio del paso
type_defs <- function(type) switch(type, "categórica" = , "ordinal" = codigo_funcion("a_categoria"),
                                   "numérica" = codigo_funcion("a_numero"), NULL)
type_code <- function(type, destino, sangria = "") {
  paste0(sangria, switch(type,
    "categórica" = paste0(destino, " <- a_categoria(x)"),
    "ordinal" = paste0(destino, " <- a_categoria(x, ordenada = TRUE)"),
    # una categórica con números en las etiquetas pasa a esos números; si no, a sus códigos del archivo
    "numérica" = paste0(destino, " <- a_numero(x)"),
    "texto" = paste0(destino, " <- as.character(x)"),
    stop(t_("Tipo desconocido: %s", type))))
}

# Definición de una función de base (R/escalas.R) para copiarla en el script
codigo_funcion <- function(nombre) paste0(nombre, " <- ", paste(deparse(utils::removeSource(get(nombre))), collapse = "\n"))

step_code <- function(s) {
  switch(s$op,
    rename = paste0("names(datos)[names(datos) == ", q(s$var), "] <- ", q(s$to)),
    label = paste0("attr(", col(s$var), ", \"label\") <- ", q(s$label)),
    dedupe = if (length(s$by)) paste0("datos <- datos[!duplicated(datos[", qv(s$by), "]), ]")
             else "datos <- datos[!duplicated(datos), ]",
    reverse = c(if (length(setdiff(s$vars, names(s$limits %||% list())))) codigo_funcion("no_respuesta"),   # categóricas
      vapply(s$vars, function(v) {
        to <- if (isTRUE(s$replace)) v else paste0(v, s$suffix %||% "_inv")
        lim <- s$limits[[v]]
        if (!is.null(lim)) paste0(col(to), " <- ifelse(", col(v), " >= ", lim$min, " & ", col(v), " <= ", lim$max, ", (", lim$min, " + ", lim$max,
                                  ") - ", col(v), ", ", col(v), ")   # fuera de la escala (98, 99…): igual")
        else paste0("nr <- no_respuesta(levels(", col(v), "))   # NS/NC, No procede…: al final\n",
                    col(to), " <- factor(", col(v), ", levels = c(rev(levels(", col(v), ")[!nr]), levels(", col(v), ")[nr]))")
      }, "", USE.NAMES = FALSE)),
    recode_many = unlist(lapply(s$vars, function(v) step_code(list(op = "recode", var = v, to = paste0(v, s$suffix %||% "_r"),
                                                                    groups = s$groups, others = s$others)))),
    weights = c(vapply(c("clave_grupo", "calcular_pesos"), codigo_funcion, ""),
      paste0("objetivos <- list(", paste(vapply(s$objetivos, function(o) {
        p <- unlist(o$p)
        paste0("\n  list(vars = ", qv(unlist(o$vars)), ", p = c(", paste0(vapply(names(p), q, ""), " = ", format(p, digits = 15, trim = TRUE), collapse = ", "), "))")
      }, ""), collapse = ","), ")"),
      paste0(col(s$to), " <- calcular_pesos(datos, objetivos",
             if (!is.null(s$inicial)) paste0(", inicial = ", col(s$inicial)),
             if (length(unlist(s$recorte)) == 2) paste0(", recorte = c(", paste(unlist(s$recorte), collapse = ", "), ")"),
             if (!is.null(s$total)) paste0(", total = ", s$total), ")")),
    aggregate = c(vapply(c("clave_grupo", "por_grupos"), codigo_funcion, ""),
      paste0(col(s$to), " <- por_grupos(datos, ", q(s$var), ", ", qv(unlist(s$by)), ", ", q(s$stat),
             if (length(unlist(s$categoria))) paste0(", categoria = ", qv(unlist(s$categoria))),
             if (!is.null(s$peso)) paste0(", peso = ", q(s$peso)), ")")),
    lump = c(vapply(c("no_respuesta", "agrupar_raras"), codigo_funcion, ""),
      vapply(names(s$raras), function(v) paste0(col(if (isTRUE(s$replace)) v else paste0(v, s$suffix %||% "_otras")),
             " <- agrupar_raras(", col(v), ", ", qv(unlist(s$raras[[v]])), ", ", q(s$otras %||% "Otras"), ")"), "", USE.NAMES = FALSE)),
    levels_copy = c(codigo_funcion("copiar_categorias"),
      vapply(unlist(s$vars), function(v) paste0(col(v), " <- copiar_categorias(", col(v), ", ", col(s$from), ")"), "", USE.NAMES = FALSE)),
    index = {
      metodo <- if ((s$method %||% "mean") %in% c("mean", "sum", "count", "pomp", "z")) s$method %||% "mean" else "mean"
      inv <- if (length(unlist(s$reversed))) paste0(", invertidos = ", qv(unlist(s$reversed)))
      if (metodo == "count") c(vapply(c("no_respuesta", "contar_items", "indice_escala"), codigo_funcion, ""),
        "# 1 si se dio la respuesta que se cuenta, 0 si otra; NS/NC, No procede… cuentan como perdidos",
        paste0("items <- contar_items(datos, ", qv(s$vars), ", marcar = ", qv(unlist(s$count)), inv, ")"),
        paste0(col(s$to), " <- indice_escala(items, \"count\", minimo = ", s$min_valid %||% ceiling(length(s$vars) / 2), ")"))
      else c(vapply(c("no_respuesta", "puntuar_item", "escala_items", "indice_escala"), codigo_funcion, ""),
        "# categóricas: 1, 2, 3… según su orden; NS/NC, No procede… cuentan como perdidos",
        paste0("items <- escala_items(datos, ", qv(s$vars),
               if (length(unlist(s$reversed))) paste0(", invertidos = ", qv(unlist(s$reversed))),
               if (isTRUE(s$rescale) || metodo == "pomp") ", igualar = TRUE", ")"),
        paste0(col(s$to), " <- indice_escala(items, ", q(metodo), ", minimo = ",
               s$min_valid %||% ceiling(length(s$vars) / 2), ")"))
    },
    append = c(paste0("otro <- caring2::read_any(", q(s$source %||% s$file), ")"),
               if (!is.null(s$origin) && nzchar(s$origin))
                 paste0("origen <- factor(rep(", qv(s$labels %||% c("Original", "Añadido")), ", c(nrow(datos), nrow(otro))), levels = ",
                        qv(s$labels %||% c("Original", "Añadido")), ")"),
               "datos <- as.data.frame(data.table::rbindlist(list(datos, otro), fill = TRUE))",
               if (!is.null(s$origin) && nzchar(s$origin)) paste0(col(s$origin), " <- origen")),
    join = {
      nombres <- character()                        # las que ya existen se llaman como en la aplicación: _2
      for (v in setdiff(unlist(s$vars), s$by_other %||% s$by)) nombres[v] <- v
      c(codigo_funcion("clave_union"),
        paste0("otro <- caring2::read_any(", q(s$source %||% s$file), ")"),
        "# cada caso, con su pareja del otro archivo por el identificador (los que no la tienen quedan vacíos)",
        paste0("fila <- match(clave_union(", col(s$by), "), clave_union(otro[[", q(s$by_other %||% s$by), "]]))"),
        paste0("for (v in ", qv(unname(nombres)), ") {"),
        "  nuevo <- v; while (nuevo %in% names(datos)) nuevo <- paste0(nuevo, \"_2\")",
        "  datos[[nuevo]] <- otro[[v]][fila]",
        "}")
    },
    labels = vapply(names(s$labels), function(v) paste0("attr(", col(v), ", \"label\") <- ", q(s$labels[[v]])), ""),
    catlabels = {
      m <- unlist(s$map)
      paste0("levels(", col(s$var), ")[match(", qv(names(m)), ", levels(", col(s$var), "))] <- ", qv(unname(m)))
    },
    recode = {
      lines <- c(paste0("x <- as.character(", col(s$var), ")"),
                 "y <- rep(NA_character_, length(x))")
      for (g in s$groups) lines <- c(lines, paste0("y[x %in% ", qv(g$from), "] <- ", q(g$name)))
      if (identical(s$others, "keep")) lines <- c(lines, "y[is.na(y)] <- x[is.na(y)]")
      nombres <- qv(vapply(s$groups, `[[`, "", "name"))
      c(lines,
        if (identical(s$others, "keep"))
          paste0("niveles <- unique(c(", nombres, ", setdiff(if (is.factor(", col(s$var), ")) levels(", col(s$var),
                 ") else sort(unique(x[!is.na(x)])), ", qv(unlist(lapply(s$groups, `[[`, "from"))), ")))")
        else paste0("niveles <- unique(", nombres, ")"),
        paste0(col(s$to), " <- factor(y, levels = niveles, ordered = is.ordered(", col(s$var), "))"))
    },
    cut = paste0(col(s$to), " <- cut(", col(s$var), ", breaks = c(-Inf, ",
                 paste(s$breaks, collapse = ", "), ", Inf), right = FALSE, ordered_result = TRUE)"),
    missing = if (is.character(s$values)) {
      paste0(col(s$var), " <- droplevels(replace(", col(s$var), ", ", col(s$var), " %in% ", qv(s$values), ", NA))")
    } else {
      paste0(col(s$var), "[", col(s$var), " %in% c(", paste(s$values, collapse = ", "), ")] <- NA")
    },
    na_label = c(paste0("if (anyNA(", col(s$var), ")) {"),
                 paste0("  y <- as.character(", col(s$var), "); y[is.na(y)] <- ", q(trimws(s$label))),
                 paste0("  ", col(s$var), " <- factor(y, levels = union(levels(", col(s$var), "), ", q(trimws(s$label)), "))"),
                 "}"),
    na_label_many = c(paste0("for (v in ", qv(unlist(s$vars)), ") {"),
                      "  if (is.factor(datos[[v]]) && anyNA(datos[[v]])) {",
                      paste0("    y <- as.character(datos[[v]]); y[is.na(y)] <- ", q(trimws(s$label))),
                      paste0("    datos[[v]] <- factor(y, levels = union(levels(datos[[v]]), ", q(trimws(s$label)), "))"),
                      "  }",
                      "}"),
    missing_many = c(paste0("for (v in ", qv(unlist(s$vars)), ") {"),
      paste0("  if (is.factor(datos[[v]])) datos[[v]] <- droplevels(replace(datos[[v]], datos[[v]] %in% ", qv(as.character(unlist(s$levels))), ", NA))"),
      paste0("  else if (is.numeric(datos[[v]])) datos[[v]][datos[[v]] %in% c(", paste(unlist(s$codes), collapse = ", "), ")] <- NA"),
      "}"),
    type = c(type_defs(s$type), paste0("x <- ", col(s$var)), type_code(s$type, col(s$var))),
    type_many = c(type_defs(s$type), paste0("for (v in ", qv(unlist(s$vars)), ") {"),
      "  x <- datos[[v]]", type_code(s$type, "datos[[v]]", "  "), "}"),
    levels = paste0(col(s$var), " <- factor(", col(s$var), ", levels = ", qv(s$levels), ")"),
    compute = c(if (grepl("\\bntiles\\s*\\(", s$expr)) paste0("ntiles <- ", paste(deparse(utils::removeSource(ntiles)), collapse = "\n")),
                if (usa_rselect(s$expr)) codigo_rselect(s$niveles),
                paste0("datos[[", q(s$to), "]] <- with(datos, ", s$expr, ")")),
    filter = paste0("datos <- subset(datos, ", s$expr, ")"),
    drop = paste0("datos <- datos[setdiff(names(datos), ", qv(s$vars), ")]"),
    mrset = {
      # la misma tabla 0/1 que usa caring2: una columna por opción, con el mismo nombre
      v <- unlist(s$vars)
      c(switch(s$type,
          dicotomias = paste0("# Cada variable es una opción; cuenta como marcada si vale ", paste(q(unlist(s$value)), collapse = " o ")),
          categorias = "# Cada variable es una mención; las opciones son sus categorías",
          paste0("# Opciones separadas por ", q(s$sep %||% ";"), " en una variable de texto")),
        mr_codigo(s$name, s$type, v, s$value, s$sep, s))
    },
    mrset_drop = paste0("conjuntos[[", q(s$name), "]] <- NULL"),
    mrset_hide = paste0("# El conjunto ", q(s$name), if (isTRUE(s$hidden)) " queda oculto" else " vuelve a verse",
                        " en los análisis (no cambia la tabla)"),
    mrset_edit = {
      rl <- unlist(s$relabel); ord <- as.character(unlist(s$order))
      c(paste0("# Etiqueta del conjunto: ", if (nzchar(s$label %||% "")) q(s$label) else "la de siempre", " (no cambia la tabla)"),
        if (length(rl) || length(ord)) c(
          paste0("m <- as.data.frame(conjuntos[[", q(s$name), "]], check.names = FALSE)"),
          if (length(rl)) c(paste0("i <- match(", qv(names(rl)), ", names(m))"),
                            paste0("names(m)[i[!is.na(i)]] <- ", qv(unname(rl)), "[!is.na(i)]")),
          if (length(ord)) paste0("m <- m[c(intersect(", qv(ord), ", names(m)), setdiff(names(m), ", qv(ord), "))]"),
          paste0("conjuntos[[", q(s$name), "]] <- m")))
    },
    mrset_merge = c(paste0("# Juntar opciones: la nueva vale 1 si el caso marcó cualquiera de las que junta"),
      # cada paso parte del conjunto sin juntar (el paso guarda todas las uniones del conjunto)
      paste0("if (is.null(sin_juntar[[", q(s$name), "]])) sin_juntar[[", q(s$name), "]] <- conjuntos[[", q(s$name), "]]"),
      paste0("m <- as.data.frame(sin_juntar[[", q(s$name), "]], check.names = FALSE)"),
      unlist(lapply(s$merge, function(g) c(
        paste0("juntas <- ", qv(unlist(g$from))),
        "nueva <- do.call(pmax, c(unname(as.list(m[juntas])), na.rm = TRUE))",
        "nueva[which(nueva == 0 & rowSums(is.na(m[juntas])) > 0)] <- NA",
        "pos <- min(match(juntas, names(m))); m <- m[setdiff(names(m), juntas)]; antes <- seq_len(pos - 1)",
        paste0("m <- cbind(m[antes], stats::setNames(data.frame(nueva), ", q(g$name), "), m[setdiff(seq_along(m), antes)])")))),
      paste0("conjuntos[[", q(s$name), "]] <- m")),
    rename_many = {
      m <- unlist(s$map)
      c(if (nzchar(s$pattern %||% "")) paste0("# Con la expresión «", s$pattern, "» → «", s$replacement %||% "", "»"),
        paste0("names(datos)[match(", qv(names(m)), ", names(datos))] <- ", qv(unname(m))))
    },
    order = c(paste0("orden <- ", qv(unlist(s$vars))),
              "datos <- datos[c(orden, setdiff(names(datos), orden))]"),
    vgroups = c("# Grupos de variables (no cambian los datos; sirven para elegir variables juntas)",
                if (any(startsWith(as.character(unlist(lapply(s$groups, `[[`, "vars"))), "mr:")))
                  "# «mr:x» es el conjunto de respuesta múltiple x",
                if (!length(s$groups)) "grupos <- list()" else
                  c("grupos <- list(",
                    paste0("  ", vapply(s$groups, function(g) paste0(q(g$name), " = ", qv(unlist(g$vars))), ""),
                           c(rep(",", length(s$groups) - 1), "")),
                    ")")),
    hidden = c("# Variables ocultas: siguen en los datos, pero no se ofrecen en los análisis",
               paste0("ocultas <- ", if (length(s$vars)) qv(unlist(s$vars)) else "character()")),
    scores = codigo_puntuaciones(s),
    cis = c("# Añade las armonizadas (genero, generacion, edad, ecivil, ideologia, religion, estudios,",
            "# actividad, ocupacion, ingresos, clase) y las escalas y Likert convertidas. Usa cisConvert() de sortCIS,",
            "# incluida en caring2, sobre el archivo original del estudio.",
            if (isTRUE(s$partidos)) c("# Detrás de cada variable de voto o de partidos añade su familia política (_fam),",
                                      "# con recodeParties() de sortCIS."),
            paste0("datos <- caring2::cis_armonizar(datos, ", q(s$archivo %||% "datos.sav"), ", estudio = ", s$estudio,
                   if (isTRUE(s$partidos)) ", partidos = TRUE",
                   if (!is.null(s$rotulo) && s$rotulo != "(agrupación)") paste0(", rotulo = ", q(s$rotulo)), ")")),
    paste("#", s$op)
  )
}

# Las opciones de un conjunto de dicotomías, en palabras (para el historial)
mr_opciones_txt <- function(s) {
  c(if (isTRUE(s$ninguno)) t_("con «Ninguno»"), if (isTRUE(s$fila_nsnc)) t_("con «NS/NC»"),
    if (identical(s$base, "opcion")) t_("% sobre quienes contestan cada pregunta"))
}

# La línea del script que calcula la tabla 0/1 de un conjunto, con las opciones que lleve `s`
mr_codigo <- function(nombre, tipo, variables, valor, sep, s) {
  paste0("conjuntos[[", q(nombre), "]] <- caring2::conjunto_respuesta_multiple(datos, ", q(tipo), ", ", qv(variables),
         if (tipo == "dicotomias") paste0(", valor = ", if (length(unlist(valor)) > 1) qv(unlist(valor)) else q(unlist(valor))),
         if (tipo == "texto") paste0(", sep = ", q(sep %||% ";")),
         if (isTRUE(s$ninguno)) ", ninguno = TRUE", if (isTRUE(s$fila_nsnc)) ", fila_nsnc = TRUE",
         if (identical(s$base, "opcion")) ", base = \"opcion\"",
         if (length(s$nsnc)) paste0(", nsnc = ", qv(unlist(s$nsnc))), if (length(s$np)) paste0(", np = ", qv(unlist(s$np))), ")")
}

#' Genera un script de R que reproduce la receta.
#' @export
recipe_to_code <- function(recipe, archivo = "datos.sav") {
  off <- vapply(recipe, function(s) isTRUE(s$off), logical(1))
  desactivados <- if (any(off)) c("# Pasos desactivados en el historial (no se aplican):",
                                  paste0("#   ", vapply(recipe[off], step_label, ""))) 
  recipe <- recipe[!off]
  out <- c(
    "# Script generado por caring2",
    paste0("# ", format(Sys.time(), "%d/%m/%Y %H:%M")),
    "# Necesita el paquete caring2 para leer los datos con las mismas reglas.",
    "",
    paste0("datos <- caring2::read_any(", q(archivo), ")"),
    if (any(vapply(recipe, function(s) s$op == "mrset", logical(1)))) "conjuntos <- list()   # conjuntos de respuesta múltiple (tablas 0/1)",
    if (any(vapply(recipe, function(s) s$op == "mrset_merge", logical(1)))) "sin_juntar <- list()  # los conjuntos antes de juntar opciones",
    desactivados,
    ""
  )
  # Cada edición de un conjunto lleva su estado completo (nombres y orden), así que solo cuenta la última:
  # las anteriores no generan código. Juntar opciones parte de cero y pierde la edición, así que se repite.
  ult_edit <- list()
  for (i in seq_along(recipe)) if (recipe[[i]]$op == "mrset_edit") ult_edit[[recipe[[i]]$name]] <- i
  ediciones <- list()
  # las variables y el valor de cada conjunto, y sus uniones: hacen falta para volver a calcularlo si cambian sus opciones
  defs <- list(); uniones <- list()
  renombra <- function(mapa) for (k in names(defs)) {
    vs <- defs[[k]]$vars
    defs[[k]]$vars <<- ifelse(vs %in% names(mapa), unname(mapa[vs]), vs)
  }
  for (i in seq_along(recipe)) {
    s <- recipe[[i]]
    if (s$op == "mrset") { defs[[s$name]] <- list(vars = unlist(s$vars), value = s$value); uniones[[s$name]] <- NULL }
    if (s$op == "mrset_merge") uniones[[s$name]] <- if (length(s$merge)) s
    if (s$op == "mrset_opciones" && !is.null(s$value) && !is.null(defs[[s$name]])) defs[[s$name]]$value <- s$value
    if (s$op == "rename") renombra(stats::setNames(s$to, s$var))
    if (s$op == "rename_many") renombra(unlist(s$map))
    if (s$op == "drop") for (k in names(defs)) defs[[k]]$vars <- setdiff(defs[[k]]$vars, unlist(s$vars))
    vigente <- s$op == "mrset_edit" && identical(ult_edit[[s$name]], i)
    if (vigente) ediciones[[s$name]] <- s
    if (s$op %in% c("mrset", "mrset_drop")) ediciones[[s$name]] <- NULL
    # si el conjunto se junta en algún paso, hay que guardar el conjunto sin juntar ANTES de editarlo
    # (juntar parte de ese guardado y buscaría los nombres de antes de editar)
    guardar <- vigente && any(vapply(recipe, function(x) identical(x$op, "mrset_merge") && identical(x$name, s$name), logical(1)))
    out <- c(out, paste0("# ", i, ". ", step_label(s)),
             if (guardar) paste0("if (is.null(sin_juntar[[", q(s$name), "]])) sin_juntar[[", q(s$name), "]] <- conjuntos[[", q(s$name), "]]"),
             if (s$op == "mrset_edit" && !vigente) "# (sustituida por una edición posterior del mismo conjunto)"
             else if (s$op == "mrset_opciones" && !is.null(defs[[s$name]])) c(
               # se calcula de nuevo con las opciones y se le vuelven a aplicar las uniones, los nombres y el orden
               mr_codigo(s$name, "dicotomias", defs[[s$name]]$vars, defs[[s$name]]$value, NULL, s),
               if (!is.null(uniones[[s$name]])) c(paste0("sin_juntar[[", q(s$name), "]] <- NULL"), step_code(uniones[[s$name]])),
               if (!is.null(ediciones[[s$name]])) step_code(ediciones[[s$name]]))
             else step_code(s),
             # un conjunto definido de nuevo empieza sin opciones juntadas
             if (s$op %in% c("mrset", "mrset_drop") && any(vapply(recipe, function(x) x$op == "mrset_merge", logical(1))))
               paste0("sin_juntar[[", q(s$name), "]] <- NULL"),
             if (s$op == "mrset_merge" && !is.null(ediciones[[s$name]]))
               c("# (se vuelven a aplicar los nombres y el orden elegidos)", step_code(ediciones[[s$name]])),
             "")
  }
  paste(out, collapse = "\n")
}
