# Herramientas de datos (fase 2) ------------------------------------------------------------
# Detección de problemas, invertir escalas, recodificar en lote, índices con alfa de
# Cronbach, unir archivos (añadir casos o variables) y libro de códigos. Las operaciones
# que cambian los datos son pasos de la receta (ver apply_step en recipe.R).

# Detectar problemas -------------------------------------------------------------------------

# Variables que parecen identificadores: un valor distinto por caso y nombre de id.
id_like_vars <- function(d) {
  if (!nrow(d)) return(character())
  names(d)[vapply(names(d), function(v) {
    x <- d[[v]]
    (is.numeric(x) || is.character(x)) && !anyNA(x) &&
      grepl("^(id|ident|identificador|registro|caso|cuestionario|n_?cuest|folio|key|clave)([_.]?[[:alnum:]]*)?$", v, ignore.case = TRUE)
  }, logical(1))]
}

missing_code_values <- c(-9, -8, -7, -1, 8, 9, 97, 98, 99, 997, 998, 999, 9997, 9998, 9999, 99999)

# Códigos de no-respuesta que se han quedado como números: valores típicos (99, 999, -9…)
# claramente separados del resto de valores.
# También los que el archivo etiqueta como no-respuesta («No sabe», «N.C.»…), aunque
# no estén separados.
suspicious_codes <- function(x) {
  if (!is.numeric(x)) return(numeric())
  u <- sort(unique(stats::na.omit(x)))
  codes <- attr(x, "codes", exact = TRUE)
  etiquetados <- if (length(codes)) {
    nr <- grepl("^(n\\.? ?s\\.?|n\\.? ?c\\.?|ns/nc|no sab|no (lo )?s[eé]([^[:alpha:]]|$)|no contest|no responde|no procede|sin respuesta|no aplicable|rechaza)",
                trimws(tolower(names(codes))))
    intersect(u, suppressWarnings(as.numeric(codes[nr])))
  } else numeric()
  cand <- u[u %in% missing_code_values]
  sep <- numeric()
  if (length(cand) && length(u) >= 3) {
    resto <- setdiff(u, cand)
    if (length(resto)) {
      lo <- min(resto); hi <- max(resto)
      rango <- max(hi - lo, 1)
      sep <- cand[(cand > hi + 0.5 * rango & cand > 1.5 * hi) | (cand < 0 & lo >= 0)]
    }
  }
  sort(union(sep, etiquetados))
}

# Lista de problemas encontrados. Cada uno: list(tipo, var, titulo, detalle, accion, n).
#   accion: "dedupe" | "dedupe_id" | "drop" | "missing" | "type" | "edit"
data_problems <- function(d) {
  out <- list()
  add <- function(...) out[[length(out) + 1]] <<- list(...)
  n <- nrow(d)
  if (!n) return(out)
  ids <- id_like_vars(d)
  # Casos duplicados (todas las variables menos los identificadores)
  otras <- setdiff(names(d), ids)
  if (length(otras)) {
    dup <- sum(duplicated(as.data.frame(lapply(d[otras], as.character))))
    if (dup > 0) add(tipo = "duplicados", var = NULL, n = dup,
                     titulo = t_(if (dup == 1) "%s caso repetido" else "%s casos repetidos", fmt_int(dup)),
                     detalle = paste0(t_("Casos con las mismas respuestas en todas las variables"),
                                      if (length(ids)) t_(" (sin contar %s)", paste(ids, collapse = ", ")), "."),
                     accion = "dedupe")
  }
  for (v in ids) {
    dup <- sum(duplicated(d[[v]]))
    if (dup > 0) add(tipo = "id_repetido", var = v, n = dup,
                     titulo = t_("Identificador repetido en %s", v),
                     detalle = t_("%s casos repiten un valor de %s que ya aparece antes.", fmt_int(dup), v),
                     accion = "dedupe_id")
  }
  for (v in names(d)) {
    x <- d[[v]]
    if (is.list(x)) next
    perd <- mean(is.na(x))
    nval <- length(unique(stats::na.omit(x)))
    if (perd == 1) {
      add(tipo = "vacia", var = v, n = n, titulo = t_("%s está vacía", v),
          detalle = t_("No tiene ningún valor válido."), accion = "drop")
      next
    }
    if (perd >= 0.9) add(tipo = "casi_vacia", var = v, n = sum(is.na(x)), titulo = t_("%s casi vacía", v),
                         detalle = t_("Le falta el %s de los valores.", fmt_pct(perd, 0)), accion = "drop")
    if (nval == 1 && !v %in% ids) add(tipo = "constante", var = v, n = n, titulo = t_("%s no varía", v),
                                      detalle = t_("Todos los casos tienen el mismo valor: no sirve para comparar."), accion = "drop")
    if (is.numeric(x)) {
      cod <- suspicious_codes(x)
      if (length(cod)) add(tipo = "codigos", var = v, n = sum(x %in% cod), values = cod,
                           titulo = t_("Posibles códigos de no-respuesta en %s", v),
                           detalle = t_("Los valores %s (%s casos) están muy separados del resto: ¿son «No sabe / No contesta»?", paste(cod, collapse = ", "), fmt_int(sum(x %in% cod))),
                           accion = "missing")
      if (!length(cod) && nval > 10) {
        q <- stats::quantile(x, c(0.25, 0.75), na.rm = TRUE)
        iqr <- q[2] - q[1]
        if (iqr > 0) {
          fuera <- sum(x < q[1] - 3 * iqr | x > q[2] + 3 * iqr, na.rm = TRUE)
          if (fuera > 0) add(tipo = "extremos", var = v, n = fuera,
                             titulo = t_("Valores extremos en %s", v),
                             detalle = t_(if (fuera == 1) "%s caso tiene valores muy alejados del resto (más de 3 rangos intercuartílicos). Revisa si son errores." else "%s casos tienen valores muy alejados del resto (más de 3 rangos intercuartílicos). Revisa si son errores.", fmt_int(fuera)),
                             accion = "edit")
        }
      }
    }
    if (is.factor(x) && nlevels(x) > 2) {
      tb <- table(x)
      raras <- names(tb)[tb > 0 & tb < max(5, 0.01 * n)]
      if (length(raras)) add(tipo = "raras", var = v, n = length(raras),
                             titulo = t_("Categorías con muy pocos casos en %s", v),
                             detalle = paste0(paste(utils::head(raras, 4), collapse = ", "), if (length(raras) > 4) ", …",
                                              t_(": conviene agruparlas o tratarlas como perdidos.")),
                             accion = "edit")
    }
    if (is.character(x) && nval <= 20 && n >= 30) {
      add(tipo = "texto_cat", var = v, n = nval, titulo = t_("%s parece categórica", v),
          detalle = t_("Es texto pero solo tiene %s valores distintos: como categórica se puede analizar.", nval),
          accion = "type")
    }
  }
  out
}

# Quitar duplicados --------------------------------------------------------------------------

dedupe_rows <- function(d, by = NULL) {
  if (length(by)) {
    for (v in by) need_var(d, v)
    key <- d[by]
  } else {
    key <- d[setdiff(names(d), id_like_vars(d))]
  }
  dup <- duplicated(as.data.frame(lapply(key, as.character)))
  subset_rows(d, !dup)
}

# Invertir escalas ----------------------------------------------------------------------------

reverse_var <- function(x, min = NULL, max = NULL) {
  if (is.factor(x)) {
    nr <- no_respuesta(levels(x))                  # NS/NC, No procede…: no son parte de la escala, se quedan al final
    out <- factor(as.character(x), levels = c(rev(levels(x)[!nr]), levels(x)[nr]), ordered = is.ordered(x))
    codes <- attr(x, "codes", exact = TRUE)
    if (length(codes)) attr(out, "codes") <- codes
    return(out)
  }
  if (!is.numeric(x)) stop(t_("Solo se pueden invertir variables numéricas o categóricas."))
  r <- rango_escala(x)
  min <- min %||% r[1]; max <- max %||% r[2]
  dentro <- !is.na(x) & x >= min & x <= max       # fuera de la escala (98, 99…): se deja como está
  out <- x; out[dentro] <- (min + max) - x[dentro]
  codes <- attr(x, "codes", exact = TRUE)          # las etiquetas de valor también se dan la vuelta
  if (length(codes)) {
    v <- suppressWarnings(as.numeric(codes)); en <- !is.na(v) & v >= min & v <= max
    codes[en] <- format((min + max) - v[en], trim = TRUE, drop0trailing = TRUE)
    attr(out, "codes") <- codes
  }
  out
}

# Escala teórica de una variable numérica: los valores observados y los etiquetados (1 = Izquierda, 10 = Derecha),
# sin los códigos de no respuesta (98, 99, «No sabe»…)
rango_escala <- function(x) {
  fuera <- suspicious_codes(x)
  codes <- attr(x, "codes", exact = TRUE)
  et <- if (length(codes)) suppressWarnings(as.numeric(codes[!no_respuesta(names(codes))])) else numeric()
  v <- setdiff(c(stats::na.omit(as.numeric(x)), stats::na.omit(et)), fuera)
  if (!length(v)) return(c(NA_real_, NA_real_))
  range(v)
}

# Índices y alfa de Cronbach -------------------------------------------------------------------

# Matriz numérica de los ítems (las categóricas se puntúan por su posición entre las que son respuesta: 1, 2,
# 3…; NS/NC, No procede… cuentan como perdidos). Ver escala_items() en R/escalas.R.
items_matrix <- function(d, vars, reversed = character(), rescale = FALSE, count = NULL) {
  for (v in vars) {
    need_var(d, v)
    if (!is.factor(d[[v]]) && !is.numeric(d[[v]])) stop(t_("La variable %s es de texto: no puede formar parte de un índice.", v))
  }
  if (length(count)) return(contar_items(d, vars, marcar = count, invertidos = intersect(reversed, vars)))
  escala_items(d, vars, invertidos = intersect(reversed, vars), igualar = isTRUE(rescale))
}

cronbach_alpha <- function(m) {
  m <- m[stats::complete.cases(m), , drop = FALSE]
  k <- ncol(m)
  if (is.null(colnames(m))) colnames(m) <- paste0("item", seq_len(k))
  if (k < 2 || nrow(m) < 3) return(list(alpha = NA_real_, n = nrow(m), items = NULL))
  a <- function(mm) {
    kk <- ncol(mm)
    vt <- stats::var(rowSums(mm))
    if (kk < 2 || !is.finite(vt) || vt == 0) return(NA_real_)
    kk / (kk - 1) * (1 - sum(apply(mm, 2, stats::var)) / vt)
  }
  total <- rowSums(m)
  items <- data.frame(
    item = colnames(m),
    r_item_total = vapply(seq_len(k), function(j) suppressWarnings(stats::cor(m[, j], total - m[, j])), numeric(1)),
    alpha_sin = vapply(seq_len(k), function(j) a(m[, -j, drop = FALSE]), numeric(1)),
    stringsAsFactors = FALSE)
  list(alpha = a(m), n = nrow(m), items = items)
}

# Diagnóstico de una escala (matriz de ítems ya invertidos e igualados, como entran en el índice):
#   alfa de Cronbach (y tipificado), omega de McDonald (modelo de un factor con lavaan), alfa ordinal
#   (correlaciones policóricas; solo si todos los ítems tienen pocas categorías) y dimensiones (análisis
#   paralelo: cuántos componentes superan a los de datos al azar; si son varios, qué ítems van con cada uno).
escala_diagnostico <- function(m, omega = TRUE, ordinal = FALSE, dims = TRUE) {
  a <- cronbach_alpha(m)
  out <- list(alpha = a$alpha, n = a$n, items = a$items, k = ncol(m))
  mc <- m[stats::complete.cases(m), , drop = FALSE]
  if (ncol(mc) < 2 || nrow(mc) < 10) return(out)
  ok <- apply(mc, 2, function(x) stats::var(x) > 0)
  if (!all(ok)) return(out)
  r <- stats::cor(mc)
  rbar <- mean(r[upper.tri(r)])
  out$alpha_tip <- ncol(mc) * rbar / (1 + (ncol(mc) - 1) * rbar)
  df <- as.data.frame(mc); names(df) <- paste0("i", seq_len(ncol(mc)))
  pocas <- all(apply(mc, 2, function(x) length(unique(x)) <= 10))
  out$ordinal_posible <- pocas
  rpol <- NULL
  if (ordinal && pocas) {
    rpol <- tryCatch(suppressWarnings(lavaan::lavCor(df, ordered = names(df))), error = function(e) NULL)
    if (!is.null(rpol)) {
      rpol <- unclass(rpol)
      rb <- mean(rpol[upper.tri(rpol)])
      out$alpha_ord <- ncol(mc) * rb / (1 + (ncol(mc) - 1) * rb)
    }
  }
  if (dims && ncol(mc) >= 3) {
    rr <- rpol %||% r
    ev <- eigen(rr, symmetric = TRUE, only.values = TRUE)$values
    semilla <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
    on.exit(if (!is.null(semilla)) assign(".Random.seed", semilla, envir = globalenv()), add = TRUE)
    set.seed(20261228)                              # el mismo resultado cada vez
    azar <- replicate(30, eigen(stats::cor(matrix(stats::rnorm(nrow(mc) * ncol(mc)), ncol = ncol(mc))),
                                symmetric = TRUE, only.values = TRUE)$values)
    umbral <- apply(azar, 1, stats::quantile, 0.95)
    nf <- 0
    while (nf < length(ev) && ev[nf + 1] > umbral[nf + 1]) nf <- nf + 1
    out$dims <- max(nf, 1)
    out$var_1 <- ev[1] / sum(ev)
    if (nf >= 2) {
      v <- eigen(rr, symmetric = TRUE)$vectors[, seq_len(nf), drop = FALSE]
      carg <- v %*% diag(sqrt(ev[seq_len(nf)]), nf)
      rot <- unclass(stats::varimax(carg)$loadings)
      out$grupos <- split(colnames(m), apply(abs(rot), 1, which.max))
    }
  }
  # con varias dimensiones, un modelo de un factor no describe la escala: no hay omega
  if (omega && ncol(mc) >= 3 && isTRUE((out$dims %||% 1) < 2)) {
    modelo <- paste("f =~", paste(names(df), collapse = " + "))
    fit <- tryCatch(suppressWarnings(lavaan::cfa(modelo, data = df, std.lv = TRUE,
                                                 ordered = if (!is.null(rpol)) names(df))), error = function(e) NULL)
    if (!is.null(fit) && isTRUE(lavaan::lavInspect(fit, "converged"))) {
      est <- lavaan::standardizedSolution(fit)
      lam <- est$est.std[est$op == "=~"]
      if (sum(lam) < 0) lam <- -lam                 # el signo del factor es arbitrario
      out$omega <- sum(lam)^2 / (sum(lam)^2 + sum(1 - lam^2))
      out$cargas <- stats::setNames(lam, colnames(m))
    }
  }
  out
}

# Frases para leer el diagnóstico
escala_lectura <- function(dg) {
  x <- character()
  a <- dg$omega %||% dg$alpha
  if (!is.null(dg$omega) && !is.na(dg$omega)) x <- c(x, t_("El omega de McDonald (%s) es la fiabilidad que hoy se recomienda: no supone, como el alfa, que todos los ítems pesen lo mismo.", fmt_num(dg$omega, 2)))
  if (!is.na(a %||% NA) && a > 0.95) x <- c(x, t_("Una fiabilidad tan alta (más de 0,95) suele indicar ítems redundantes, que preguntan casi lo mismo."))
  if (!is.na(dg$alpha %||% NA) && (dg$k %||% 0) >= 10) x <- c(x, t_("Con muchos ítems el alfa sube aunque se relacionen poco entre sí: mírala junto a las correlaciones con el resto."))
  if (isTRUE((dg$dims %||% 1) >= 2)) x <- c(x, t_("Los ítems parecen medir %s cosas distintas: quizá convenga hacer un índice para cada grupo. Por eso no se calcula el omega, que supone una sola.", dg$dims))
  else if (!is.na(a %||% NA) && a < 0.5) x <- c(x, t_("Los ítems apenas se relacionan entre sí: así no forman una escala. Revisa si de verdad miden lo mismo o si alguno va en sentido contrario."))
  else if (!is.null(dg$dims)) x <- c(x, t_("Los ítems parecen medir una sola cosa: el primer componente resume el %s de su variación.", fmt_pct(dg$var_1, 0)))
  x
}

alpha_text <- function(a) {
  if (is.na(a)) return(t_("no se puede calcular"))
  paste0(fmt_num(a, 2), " (", t_(if (a >= 0.9) "excelente" else if (a >= 0.8) "buena" else if (a >= 0.7) "aceptable"
         else if (a >= 0.6) "dudosa" else "baja"), ")")
}

# El índice: `method` mean, sum, pomp (de 0 a 100) o z (tipificado); pomp iguala siempre las escalas de los ítems.
build_index <- function(d, vars, method = "mean", min_valid = NULL, reversed = character(), rescale = FALSE, count = NULL) {
  method <- if (method %in% c("mean", "sum", "count", "pomp", "z")) method else "mean"
  if (method == "count" && !length(count)) stop(t_("Elige qué respuesta se cuenta."))
  m <- items_matrix(d, vars, reversed, rescale || method == "pomp", if (method == "count") unlist(count))
  indice_escala(m, method, min_valid %||% ceiling(ncol(m) / 2))
}

# Tramos propuestos para una numérica (puntos donde empieza cada tramo, sin el primero): de igual amplitud,
# con los mismos casos (cuantiles) o con cortes redondos (10, 20, 30…). Sin los códigos de no respuesta.
cortes_auto <- function(x, n = 4, modo = "iguales") {
  x <- x[!is.na(x)]; x <- x[!x %in% suspicious_codes(x)]
  if (length(unique(x)) < 2) return(numeric())
  r <- range(x)
  br <- switch(modo,
    cuantiles = unique(stats::quantile(x, seq_len(n - 1) / n, names = FALSE, type = 1)),
    redondos = {                                       # el paso redondo más pequeño que no da más de n tramos
      base <- 10^floor(log10((r[2] - r[1]) / n))
      pasos <- sort(c(1, 2, 2.5, 5, 10, 20, 25, 50) * base)
      cortes <- function(a) { c0 <- floor(r[1] / a) * a; if (c0 + a > r[2]) return(numeric()); v <- seq(c0 + a, r[2], by = a); v[v > r[1] & v < r[2]] }
      ok <- Filter(function(a) length(cortes(a)) + 1 <= n, pasos)
      cortes(if (length(ok)) ok[[1]] else max(pasos))
    },
    { a <- (r[2] - r[1]) / n; r[1] + a * seq_len(n - 1) })
  br <- br[br > r[1]]
  if (modo == "iguales") signif(br, 3) else br
}
fmt_cortes <- function(br) format(br, trim = TRUE, drop0trailing = TRUE, scientific = FALSE)

# Unir archivos --------------------------------------------------------------------------------
# El archivo que se une se guarda en <proyecto>/anexos/ y el paso de la receta guarda su
# nombre; así la receta se puede volver a aplicar siempre sobre los datos originales.

annex_dir <- function(dir) file.path(dir, "anexos")

annex_file <- function(dir, file) {
  if (is.null(dir)) stop(t_("Este paso necesita la carpeta del proyecto."))
  if (!grepl("^[a-f0-9]{8,40}\\.[a-z0-9]{1,6}$", file %||% "")) stop(t_("Archivo anexo no válido."))
  f <- file.path(annex_dir(dir), file)
  if (!file.exists(f)) stop(t_("No se encuentra el archivo que se unió (%s).", file))
  f
}

.annex_cache <- new.env(parent = emptyenv())

read_annex <- function(dir, file) {
  f <- annex_file(dir, file)
  key <- paste(normalizePath(f), file.mtime(f))
  if (!is.null(.annex_cache[[key]])) return(.annex_cache[[key]])
  d <- read_any_app(f)
  .annex_cache[[key]] <- d
  d
}

# Guarda un archivo subido como anexo del proyecto (comprueba tamaño y cuota).
save_annex <- function(con, user, dir, file_path, file_name) {
  ext <- file_ext(file_name)
  err <- error_formato_app(ext)
  if (!is.null(err)) return(list(ok = FALSE, error = err))
  max_mb <- as.numeric(get_setting(con, "max_mb"))
  if (isTRUE(file.size(file_path) > max_mb * 1024^2)) {
    return(list(ok = FALSE, error = paste0(t_("El archivo pesa "), fmt_bytes(file.size(file_path)),
                                           t_(" y el máximo permitido es "), fmt_num(max_mb, 0), t_(" MB."))))
  }
  if (!is.null(user) && user_bytes(con, user$id) + file.size(file_path) > user_quota_mb(con, user) * 1024^2) {
    return(list(ok = FALSE, error = t_("No queda espacio en tu cuenta. Borra algún proyecto o pide más cuota.")))
  }
  d <- tryCatch(read_any_app(file_path, ext), error = function(e) e)
  if (inherits(d, "error")) return(list(ok = FALSE, error = paste(t_("No se ha podido leer el archivo:"), error_es(d))))
  dir.create(annex_dir(dir), showWarnings = FALSE)
  name <- paste0(substr(gsub("-", "", new_id()), 1, 16), ".", ext)
  file.copy(file_path, file.path(annex_dir(dir), name))
  list(ok = TRUE, file = name, data = d)
}

# Une dos bases caso a caso (las variables se emparejan por nombre).
bind_cases <- function(a, b, origin = NULL, origin_labels = c("Original", "Añadido")) {
  vars <- union(names(a), names(b))
  out <- lapply(vars, function(v) {
    x <- a[[v]]; y <- b[[v]]
    if (is.null(x)) x <- rep(NA, nrow(a))
    if (is.null(y)) y <- rep(NA, nrow(b))
    lab <- attr(a[[v]], "label", exact = TRUE) %||% attr(b[[v]], "label", exact = TRUE)
    codes <- attr(a[[v]], "codes", exact = TRUE) %||% attr(b[[v]], "codes", exact = TRUE)
    r <- if ((is.numeric(x) || all(is.na(x))) && (is.numeric(y) || all(is.na(y))) && !is.factor(x) && !is.factor(y)) {
      c(as.numeric(x), as.numeric(y))
    } else if (inherits(x, "Date") && inherits(y, "Date")) {
      c(x, y)
    } else if (is.factor(x) || is.factor(y)) {
      lv <- unique(c(if (is.factor(x)) levels(x) else sort(unique(stats::na.omit(as.character(x)))),
                     if (is.factor(y)) levels(y) else sort(unique(stats::na.omit(as.character(y))))))
      factor(c(as.character(x), as.character(y)), levels = lv, ordered = is.ordered(x) && is.ordered(y))
    } else {
      c(as.character(x), as.character(y))
    }
    if (!is.null(lab)) attr(r, "label") <- lab
    if (length(codes) && is.factor(r)) attr(r, "codes") <- codes
    r
  })
  names(out) <- vars
  out <- as.data.frame(out, check.names = FALSE, stringsAsFactors = FALSE)
  if (!is.null(origin) && nzchar(origin)) {
    f <- factor(rep(origin_labels, c(nrow(a), nrow(b))), levels = origin_labels)
    attr(f, "label") <- t_("Archivo de origen")
    out[[origin]] <- f
  }
  out
}

# Añade a `a` variables de `b` emparejando casos por clave (se conservan todos los casos de a).
# Identificador para emparejar casos (solo base: se copia en el script). Sin espacios a los lados y, si todo son
# números, como número: «001», « 1 » y 1 son el mismo caso.
clave_union <- function(x) {
  s <- trimws(as.character(x)); s[!is.na(s) & s == ""] <- NA
  n <- suppressWarnings(as.numeric(s))
  if (all(is.na(s) | !is.na(n))) s[!is.na(n)] <- as.character(n[!is.na(n)])
  s
}

join_vars <- function(a, b, by, by_other = by, vars = NULL) {
  need_var(a, by)
  if (!by_other %in% names(b)) stop(t_("La variable clave «%s» no está en el otro archivo.", by_other))
  kb <- clave_union(b[[by_other]])
  if (anyDuplicated(kb[!is.na(kb)])) stop(t_("La clave «%s» se repite en el otro archivo: cada caso debe aparecer una sola vez.", by_other))
  vars <- setdiff(vars %||% names(b), by_other)
  if (!length(vars)) stop(t_("Elige al menos una variable para añadir."))
  idx <- match(clave_union(a[[by]]), kb)
  if (all(is.na(idx))) stop(t_("Ningún caso coincide: revisa que las claves sean las mismas en los dos archivos."))
  for (v in vars) {
    nv <- v
    while (nv %in% names(a)) nv <- paste0(nv, "_2")
    x <- b[[v]]
    y <- x[idx]
    attributes(y) <- attributes(x)[setdiff(names(attributes(x)), c("names", "dim", "dimnames"))]
    a[[nv]] <- y
  }
  a
}

# Libro de códigos ---------------------------------------------------------------------------

codebook_df <- function(d) {
  do.call(rbind, lapply(names(d), function(v) {
    x <- d[[v]]
    tipo <- var_type(x)
    valores <- if (is.factor(x)) {
      tb <- table(x)
      codes <- attr(x, "codes", exact = TRUE)
      paste0(vapply(names(tb), function(l) {
        cod <- if (length(codes) && l %in% names(codes)) paste0(codes[[l]], " = ") else ""
        paste0(cod, l, " (", fmt_int(tb[[l]]), ")")
      }, ""), collapse = "\n")
    } else if (is.numeric(x)) {
      if (all(is.na(x))) "—" else t_("Mín. %s · Máx. %s · Media %s", fmt_num(min(x, na.rm = TRUE)), fmt_num(max(x, na.rm = TRUE)), fmt_num(mean(x, na.rm = TRUE)))
    } else if (inherits(x, c("Date", "POSIXct"))) {
      if (all(is.na(x))) "—" else paste(min(x, na.rm = TRUE), "–", max(x, na.rm = TRUE))
    } else {
      t_("%s valores distintos", fmt_int(length(unique(stats::na.omit(x)))))
    }
    data.frame(Variable = v, Etiqueta = attr(x, "label", exact = TRUE) %||% "", Tipo = t_(tipo),
               Valores = valores, Válidos = fmt_int(sum(!is.na(x))), Perdidos = fmt_int(sum(is.na(x))),
               check.names = FALSE, stringsAsFactors = FALSE)
  }))
}

codebook_mr <- function(d) {
  sets <- mrsets(d)
  if (!length(sets)) return(NULL)
  do.call(rbind, lapply(sets, function(s) data.frame(
    Conjunto = s$name, Etiqueta = s$label %||% "",
    Tipo = t_(switch(s$type, dicotomias = "Dicotomías", categorias = "Categorías", "Texto")),
    Variables = paste(s$vars, collapse = ", "), check.names = FALSE, stringsAsFactors = FALSE)))
}

write_codebook <- function(d, file, format = "docx", title = t_("Libro de códigos"), recipe = list()) {
  cb <- codebook_df(d)
  mr <- codebook_mr(d)
  names(cb) <- t_(names(cb))
  if (!is.null(mr)) names(mr) <- t_(names(mr))
  if (format == "xlsx") {
    wb <- openxlsx::createWorkbook()
    hs <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#236CDB", fontColour = "#FFFFFF")
    ws <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
    openxlsx::addWorksheet(wb, "Variables")
    openxlsx::writeData(wb, "Variables", cb, headerStyle = hs)
    openxlsx::addStyle(wb, "Variables", ws, rows = 2:(nrow(cb) + 1), cols = 1:ncol(cb), gridExpand = TRUE)
    openxlsx::setColWidths(wb, "Variables", 1:6, c(18, 40, 12, 50, 10, 10))
    openxlsx::freezePane(wb, "Variables", firstRow = TRUE)
    if (!is.null(mr)) {
      openxlsx::addWorksheet(wb, t_("Respuesta múltiple"))
      openxlsx::writeData(wb, t_("Respuesta múltiple"), mr, headerStyle = hs)
    }
    if (length(recipe)) {
      openxlsx::addWorksheet(wb, t_("Cambios"))
      openxlsx::writeData(wb, t_("Cambios"), stats::setNames(data.frame(seq_along(recipe), vapply(recipe, step_label, "")), t_(c("Paso", "Cambio"))),
                          headerStyle = hs)
      openxlsx::setColWidths(wb, t_("Cambios"), 2, 90)
    }
    openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
    return(invisible(file))
  }
  doc <- officer::read_docx()
  doc <- officer::body_add_par(doc, title, style = "heading 1")
  doc <- officer::body_add_par(doc, paste0(t_("%s casos · %s variables · ", fmt_int(nrow(d)), ncol(d)),
                                           format(Sys.Date(), "%d/%m/%Y")), style = "Normal")
  ft <- flextable_caring(cb)
  ft <- quiet_ft(flextable::fit_to_width(ft, 6.5))
  doc <- quiet_ft(flextable::body_add_flextable(doc, ft))
  if (!is.null(mr)) {
    doc <- officer::body_add_par(doc, t_("Conjuntos de respuesta múltiple"), style = "heading 2")
    doc <- quiet_ft(flextable::body_add_flextable(doc, quiet_ft(flextable::fit_to_width(flextable_caring(mr), 6.5))))
  }
  if (length(recipe)) {
    doc <- officer::body_add_par(doc, t_("Cambios sobre los datos originales"), style = "heading 2")
    for (i in seq_along(recipe)) doc <- officer::body_add_par(doc, paste0(i, ". ", step_label(recipe[[i]])), style = "Normal")
  }
  quiet_ft(print(doc, target = file))
  invisible(file)
}
