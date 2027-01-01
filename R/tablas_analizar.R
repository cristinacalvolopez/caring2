# Tablas del paso Analizar -----------------------------------------------------------------
# Las tablas que acompañan a la red: asociaciones del log-lineal, coeficientes de la regresión y
# (en mod_redes.R) efectos marginales. Cada una se describe con un «proveedor» (al final del fichero).

# Valor S (sorpresa) de un p: -log2(p), como lo calcula glmCoin en s.value. p = 0 daría infinito,
# que no se puede dibujar: se limita al mismo tope que usa netCoin.
s_valor <- function(p) pmin(-log2(p), -log2(.Machine$double.xmin))

stars_p <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ""))))

fmt_p_tabla <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "< 0,001", fmt_num(p, 3)))

# Tabla ordenable (reactable) con columnas de texto y de medidas. `tab` lleva una columna por cada
# definición de `defs` (id = nombre de columna): detrás de cada celda queda el número, para ordenar bien,
# y `cell` lo escribe como se ve. Cada definición es list(id, name, tipo, align, minWidth, show, cell);
# `tipo` es la medida a la que pertenece (la que muestran u ocultan las casillas) y vacío si es fija.
# Las columnas con el mismo `grupo` llevan ese título por encima, en una primera fila de cabecera.
# `ocultas` son las medidas que no se muestran al dibujarla. Devuelve el widget y, por medida, los
# ids de sus columnas (para mostrarlas u ocultarlas desde el navegador sin redibujar).
tabla_medidas <- function(tab, defs, tipos, ocultas = character(), orden = NULL, pagina = 50) {
  cols <- lapply(defs, function(df) reactable::colDef(
    name = df$name, align = df$align %||% "right", minWidth = df$minWidth %||% 80, sortNALast = TRUE,
    show = isTRUE(df$show %||% TRUE) && !(df$tipo %||% "") %in% ocultas, cell = df$cell,
    headerStyle = if (grepl("\n", df$name, fixed = TRUE)) list(whiteSpace = "pre-line")
                  else if (!is.null(df$grupo)) list(whiteSpace = "normal")))     # las categorías largas, en varias líneas
  id <- vapply(defs, `[[`, "", "id")
  names(cols) <- id
  grupo <- vapply(defs, function(df) df$grupo %||% "", "")
  grupos <- lapply(unique(grupo[nzchar(grupo)]), function(g) reactable::colGroup(name = g, columns = id[grupo == g]))
  widget <- reactable::reactable(tab, columns = cols, columnGroups = if (length(grupos)) grupos, defaultSorted = orden,
    sortable = TRUE, pagination = nrow(tab) > pagina, defaultPageSize = pagina, compact = TRUE, striped = TRUE,
    highlight = TRUE, rownames = FALSE, language = reactable_es(),     # sin ello, los nombres de fila son otra columna
    defaultColDef = reactable::colDef(headerStyle = list(whiteSpace = "nowrap")))
  tp <- vapply(defs, function(df) df$tipo %||% "", "")
  list(widget = widget, n = nrow(tab), ids = stats::setNames(lapply(names(tipos), function(t) id[tp == t]), names(tipos)))
}

# Asociaciones del log-lineal -----------------------------------------------------------------

# Medidas que se pueden mostrar u ocultar (nombre interno → texto del control)
loglin_tipos <- c("Efecto" = "Efecto (λ)", "EE" = "Error estándar", "z" = "z", "p" = "p",
                  "S" = "Valor S (−log₂ p)", "Sig." = "Significación")

# Texto del ajuste del modelo (L², grados de libertad y p) que logCoin deja en la nota de la red.
loglin_ajuste <- function(net) {
  nota <- net$options$note
  if (is.null(nota) || !length(nota)) return("")
  nota <- gsub("<[^>]+>", " ", paste(nota, collapse = " "))
  m <- regmatches(nota, regexec("L2=\\s*([-0-9.e+]+);\\s*d\\.f\\.=\\s*([0-9]+);\\s*p\\(>X\\^2\\)=\\s*([0-9][-0-9.e+]*[0-9]|[0-9])", nota))[[1]]
  if (length(m) < 4) return("")
  paste0(t_("Ajuste del modelo: L² = "), fmt_num(as.numeric(m[2])), t_(", gl = "), m[3], ", ", p_txt(as.numeric(m[4])), ".")
}

# Una fila por enlace: asociación (categorías unidas), orden, efecto, error estándar, z, p y S.
# Las interacciones de orden 3 o más llegan a la red como un nodo auxiliar unido a cada categoría
# (nodo «uNN»): se vuelven a juntar en una sola fila. Devuelve NULL si no hay enlaces.
loglin_parts <- function(net) {
  lk <- net$links
  if (is.null(lk) || !nrow(lk) || !all(c("Source", "Target", "Estimate") %in% names(lk))) return(NULL)
  nd <- net$nodes
  col <- net$options$nodeName %||% "nombre"
  ids <- as.character(nd[[col]] %||% rownames(nd))
  lab <- as.character(if ("etiqueta" %in% names(nd)) nd$etiqueta else ids)
  lab[is.na(lab)] <- ids[is.na(lab)]
  nombre <- function(x) { i <- match(x, ids); ifelse(is.na(i), x, lab[i]) }
  zc <- if ("z value" %in% names(lk)) "z value" else NA
  pc <- intersect(c("Pr(>z)", "Pr(>|z|)"), names(lk))[1]
  ord <- if ("order" %in% names(lk)) lk$order else rep(2, nrow(lk))
  src <- as.character(lk$Source); tgt <- as.character(lk$Target)
  alta <- ord > 2
  filas <- list()
  for (i in which(!alta)) filas[[length(filas) + 1]] <- list(
    aso = paste(nombre(src[i]), nombre(tgt[i]), sep = " — "), orden = ord[i], i = i)
  for (u in unique(src[alta])) {
    k <- which(alta & src == u)
    filas[[length(filas) + 1]] <- list(aso = paste(nombre(tgt[k]), collapse = " × "), orden = ord[k[1]], i = k[1])
  }
  if (!length(filas)) return(NULL)
  idx <- vapply(filas, `[[`, 1L, "i")
  df <- data.frame(
    aso = vapply(filas, `[[`, "", "aso"), orden = vapply(filas, `[[`, 0, "orden"),
    efecto = lk$Estimate[idx], ee = if ("Std. Error" %in% names(lk)) lk[["Std. Error"]][idx] else NA_real_,
    z = if (!is.na(zc)) lk[[zc]][idx] else NA_real_, p = if (!is.na(pc)) lk[[pc]][idx] else NA_real_,
    stringsAsFactors = FALSE)
  df$s <- s_valor(df$p)
  df[order(-df$efecto), , drop = FALSE]
}

# La tabla como data.frame de texto (coma decimal), para guardarla en los resultados y llevarla a
# informes y presentaciones. `tipos` son las medidas que se muestran (loglin_tipos); NULL, todas.
loglin_df <- function(net, tipos = NULL) {
  pr <- loglin_parts(net)
  if (is.null(pr)) return(NULL)
  if (is.null(tipos)) tipos <- names(loglin_tipos)
  df <- data.frame(`Asociación` = pr$aso, check.names = FALSE, stringsAsFactors = FALSE)
  if (any(pr$orden > 2)) df$Orden <- as.integer(pr$orden)
  if ("Efecto" %in% tipos) df$`Efecto (λ)` <- fmt_num(pr$efecto, 3)
  if ("EE" %in% tipos) df$`Error estándar` <- fmt_num(pr$ee, 3)
  if ("z" %in% tipos) df$z <- fmt_num(pr$z, 2)
  if ("p" %in% tipos) df$p <- fmt_p_tabla(pr$p)
  if ("S" %in% tipos) df$S <- fmt_num(pr$s, 1)
  if ("Sig." %in% tipos) df$`Sig.` <- stars_p(pr$p)
  df
}

# La misma tabla ordenable. `ocultas` son las medidas (loglin_tipos) que no se muestran al dibujarla.
loglin_reactable <- function(net, ocultas = character()) {
  pr <- loglin_parts(net)
  if (is.null(pr)) return(NULL)
  tab <- data.frame(c1 = pr$aso, c2 = pr$orden, c3 = pr$efecto, c4 = pr$ee, c5 = pr$z, c6 = pr$p,
                    c7 = pr$s, c8 = nchar(stars_p(pr$p)), stringsAsFactors = FALSE)
  defs <- list(
    list(id = "c1", name = t_("Asociación"), align = "left", minWidth = 260),
    list(id = "c2", name = t_("Orden"), minWidth = 60, show = any(pr$orden > 2)),
    list(id = "c3", name = t_("Efecto (λ)"), tipo = "Efecto", cell = function(v) fmt_num(v, 3)),
    list(id = "c4", name = t_("Error estándar"), tipo = "EE", minWidth = 100, cell = function(v) fmt_num(v, 3)),
    list(id = "c5", name = "z", tipo = "z", minWidth = 60, cell = function(v) fmt_num(v, 2)),
    list(id = "c6", name = "p", tipo = "p", minWidth = 70, cell = function(v) fmt_p_tabla(v)),
    list(id = "c7", name = "S", tipo = "S", minWidth = 60, cell = function(v) fmt_num(v, 1)),
    list(id = "c8", name = "Sig.", tipo = "Sig.", minWidth = 60, cell = function(v) strrep("*", v)))
  tabla_medidas(tab, defs, loglin_tipos, ocultas, orden = list(c3 = "desc"))
}

# Coeficientes de la regresión ------------------------------------------------------------------
# Todos los coeficientes de cada ecuación de glmCoin (net$coeffs), sin la constante: una fila por
# variable explicativa (o categoría) y variable explicada. A diferencia de los efectos marginales,
# traen p y valor S exactos del modelo.

coef_tipos <- c("b" = "Coeficiente", "EE" = "Error estándar", "est" = "Estadístico (t o z)", "p" = "p",
                "S" = "Valor S (−log₂ p)", "IC" = "Intervalo de confianza 95%", "OR" = "Odds ratio (e^b)",
                "Sig." = "Significación")

# Nombre legible de la variable explicada a partir del «Target» de glmCoin: «ingresos», «internet_Sí:1»
# (dicotómica: la variable y su categoría) o «educacion:Postgrado» (politómica).
reg_dep_label <- function(d, spec, target, family = "gaussian") {
  dep <- spec$dep[nzchar(spec$dep)]
  vapply(as.character(target), function(t) {
    if (identical(family, "multinomial") && grepl(":", t, fixed = TRUE)) {
      v <- sub(":.*$", "", t)
      return(if (v %in% names(d)) paste0(var_label(d, v), ": ", sub("^[^:]*:", "", t)) else t)
    }
    t <- sub(":[^:]*$", "", t)                        # «internet_Sí:1» → «internet_Sí»
    if (t %in% dep) return(var_label(d, t))
    for (v in dep) if (startsWith(t, paste0(v, "_"))) return(paste0(var_label(d, v), ": ", substring(t, nchar(v) + 2)))
    t
  }, "", USE.NAMES = FALSE)
}

# «genero:Hombre» → «Género: Hombre»; «edad» → «Edad»
reg_term_label <- function(d, source) {
  vapply(as.character(source), function(s) {
    v <- sub(":.*$", "", s)
    if (grepl(":", s, fixed = TRUE) && v %in% names(d)) return(paste0(var_label(d, v), ": ", sub("^[^:]*:", "", s)))
    if (s %in% names(d)) var_label(d, s) else s
  }, "", USE.NAMES = FALSE)
}

# Una fila por coeficiente. Devuelve NULL si la red no trae los coeficientes (versión antigua de netCoin).
coef_parts <- function(d, net, spec) {
  cf <- net$coeffs; eqs <- net$equations
  if (is.null(cf) || !length(cf)) return(NULL)
  filas <- lapply(seq_along(cf), function(e) {
    x <- cf[[e]]
    if (is.null(x) || !nrow(x)) return(NULL)
    fam <- if (!is.null(eqs) && "family" %in% names(eqs) && e <= nrow(eqs)) as.character(eqs$family[e]) else "gaussian"
    x <- x[!x$term %in% "(Intercept)", , drop = FALSE]
    if (!nrow(x)) return(NULL)
    data.frame(eq = e, explicada = reg_dep_label(d, spec, x$Target, fam), variable = reg_term_label(d, x$Source),
               b = x$estimate, ee = x$std.error, est = x$statistic, p = x$p.value,
               lo = x$conf.low, hi = x$conf.high, or = if (fam == "gaussian") NA_real_ else exp(x$estimate),
               stringsAsFactors = FALSE)
  })
  df <- do.call(rbind, filas)
  if (is.null(df) || !nrow(df)) return(NULL)
  df$s <- s_valor(df$p)
  df
}

# Ajuste de cada modelo (n, R², AIC y BIC), para la nota bajo la tabla
coef_nota <- function(d, net, spec) {
  eqs <- net$equations
  if (is.null(eqs) || !nrow(eqs)) return("")
  v <- function(x, dig = 3) if (is.null(x) || is.na(x)) NULL else fmt_num(x, dig)
  trozos <- vapply(seq_len(nrow(eqs)), function(e) {
    obj <- net$coeffs[[e]]
    fam <- as.character(eqs$family[e])
    nom <- if (!is.null(obj) && nrow(obj)) unique(reg_dep_label(d, spec, obj$Target, fam))[1] else paste(t_("Modelo"), e)
    r2 <- if (fam == "gaussian") v(eqs$r2[e]) else v(eqs$r2.nagelkerke[e]) %||% v(eqs$r2[e])
    paste0(nom, ": n = ", fmt_int(eqs$n_obs[e]),
           if (!is.null(r2)) paste0(", R²", if (fam != "gaussian") " (Nagelkerke)", " = ", r2),
           if (!is.null(v(eqs$aic[e], 1))) paste0(", AIC = ", v(eqs$aic[e], 1)),
           if (!is.null(v(eqs$bic[e], 1))) paste0(", BIC = ", v(eqs$bic[e], 1)))
  }, "")
  paste(trozos, collapse = " · ")
}

coef_df <- function(d, net, spec, tipos = NULL) {
  pr <- coef_parts(d, net, spec)
  if (is.null(pr)) return(NULL)
  if (is.null(tipos)) tipos <- names(coef_tipos)
  fam_nom <- if (any(!is.na(pr$or))) "z / t" else "t"
  df <- data.frame(check.names = FALSE, stringsAsFactors = FALSE, Variable = pr$variable)
  if (length(unique(pr$explicada)) > 1) df <- cbind(`Variable explicada` = pr$explicada, df)
  if ("b" %in% tipos) df$b <- fmt_num(pr$b, 3)
  if ("EE" %in% tipos) df$`Error estándar` <- fmt_num(pr$ee, 3)
  if ("est" %in% tipos) df[[fam_nom]] <- fmt_num(pr$est, 2)
  if ("p" %in% tipos) df$p <- fmt_p_tabla(pr$p)
  if ("S" %in% tipos) df$S <- fmt_num(pr$s, 1)
  if ("IC" %in% tipos) df$`IC 95%` <- paste0("[", fmt_num(pr$lo, 3), "; ", fmt_num(pr$hi, 3), "]")
  if ("OR" %in% tipos && any(!is.na(pr$or))) df$`Odds ratio` <- ifelse(is.na(pr$or), "", fmt_num(pr$or, 3))
  if ("Sig." %in% tipos) df$`Sig.` <- stars_p(pr$p)
  df
}

coef_reactable <- function(d, net, spec, ocultas = character()) {
  pr <- coef_parts(d, net, spec)
  if (is.null(pr)) return(NULL)
  tab <- data.frame(c1 = pr$explicada, c2 = pr$variable, c3 = pr$b, c4 = pr$ee, c5 = pr$est, c6 = pr$p, c7 = pr$s,
                    c8 = pr$lo, c9 = pr$hi, c10 = pr$or, c11 = nchar(stars_p(pr$p)), stringsAsFactors = FALSE)
  defs <- list(
    list(id = "c1", name = t_("Variable explicada"), align = "left", minWidth = 150, show = length(unique(pr$explicada)) > 1),
    list(id = "c2", name = "Variable", align = "left", minWidth = 200),
    list(id = "c3", name = "b", tipo = "b", minWidth = 70, cell = function(v) fmt_num(v, 3)),
    list(id = "c4", name = t_("Error estándar"), tipo = "EE", minWidth = 100, cell = function(v) fmt_num(v, 3)),
    list(id = "c5", name = "t / z", tipo = "est", minWidth = 60, cell = function(v) fmt_num(v, 2)),
    list(id = "c6", name = "p", tipo = "p", minWidth = 70, cell = function(v) fmt_p_tabla(v)),
    list(id = "c7", name = "S", tipo = "S", minWidth = 60, cell = function(v) fmt_num(v, 1)),
    list(id = "c8", name = t_("IC 95% inf."), tipo = "IC", minWidth = 90, cell = function(v) fmt_num(v, 3)),
    list(id = "c9", name = t_("IC 95% sup."), tipo = "IC", minWidth = 90, cell = function(v) fmt_num(v, 3)),
    list(id = "c10", name = t_("Odds ratio"), tipo = "OR", minWidth = 90, show = any(!is.na(pr$or)),
         cell = function(v) if (is.na(v)) "" else fmt_num(v, 3)),
    list(id = "c11", name = "Sig.", tipo = "Sig.", minWidth = 60, cell = function(v) strrep("*", v)))
  tabla_medidas(tab, defs, coef_tipos, ocultas)
}

# Relaciones entre categorías y frecuencias (Coincidencias e Incidencias) -------------------
# Las dos tablas salen de la red: los enlaces (parejas de categorías u opciones con sus estadísticos) y
# los nodos (cuántos casos tiene cada una). Los nombres pueden ser los de las variables o las etiquetas.

# Una fila por nodo, con su nombre de las dos maneras: `ident` (nombre de la variable: «genero:Hombre») y
# `etiq` («Hombre (Género)»), y por separado la variable o el conjunto (`grupo`, `grupo_id`) y la categoría u
# opción (`opcion`, `opcion_id`), con su frecuencia `n` y su porcentaje `pct`.
nodos_tabla <- function(d, net, spec) {
  nd <- net$nodes
  if (is.null(nd) || !nrow(nd)) return(NULL)
  id <- as.character(nd[[net$options$nodeName %||% "nombre"]] %||% rownames(nd))
  fc <- intersect(c("frecuencia", "frequency"), names(nd))[1]          # netCoin la traduce con language = "es"
  n <- if (!is.na(fc)) as.numeric(nd[[fc]]) else rep(NA_real_, length(id))
  pct <- if ("%" %in% names(nd)) as.numeric(nd[["%"]]) else rep(NA_real_, length(id))
  if (identical(spec$type, "multiple")) {
    mr <- attr(net, "mr_nodos", exact = TRUE)
    i <- if (is.null(mr)) rep(NA_integer_, length(id)) else match(id, mr$nombre)
    pick <- function(k, alt) if (is.null(mr)) alt else ifelse(is.na(i), alt, mr[[k]][i])
    grupo <- pick("grupo", if ("grupo" %in% names(nd)) as.character(nd$grupo) else rep("", length(id)))
    opcion <- pick("opcion", id)
    out <- data.frame(id = id, etiq = id, ident = pick("ident", id), grupo = grupo, grupo_id = pick("grupo_id", grupo),
                      opcion = opcion, opcion_id = pick("opcion_id", opcion), stringsAsFactors = FALSE)
  } else {
    vars <- as.character(spec$vars)
    v <- vapply(id, function(x) {
      h <- vars[startsWith(x, paste0(vars, ":"))]
      if (length(h)) h[which.max(nchar(h))] else NA_character_
    }, "", USE.NAMES = FALSE)
    cat <- ifelse(is.na(v), id, substring(id, nchar(ifelse(is.na(v), "", v)) + 2))
    grupo <- vapply(v, function(x) if (is.na(x) || !x %in% names(d)) "" else var_label(d, x), "", USE.NAMES = FALSE)
    out <- data.frame(id = id, etiq = ifelse(is.na(v), id, paste0(cat, " (", grupo, ")")), ident = id, grupo = grupo,
                      grupo_id = ifelse(is.na(v), "", v), opcion = cat, opcion_id = cat, stringsAsFactors = FALSE)
  }
  out$n <- n; out$pct <- pct
  out
}

# Columna de los enlaces de cada estadístico (netCoin llama «Russell» al relativo)
medida_columna <- function(m) ifelse(m == "relative", "Russell", m)

nombre_medida <- function(m) {
  if (identical(m, "Haberman")) return("Haberman")
  n <- names(similarity_measures)[similarity_measures == m][1]
  if (is.na(n)) m else t_(n)
}

# Estadísticos que la red calculó y que están de verdad en los enlaces (los informes antiguos, con una sola medida)
rel_medidas <- function(spec, links = NULL) {
  m <- net_procedures(spec)
  if (!is.null(links)) m <- m[medida_columna(m) %in% names(links)]
  m
}

# Medidas que se pueden mostrar u ocultar: los estadísticos de esta red y después p, S y la significación
rel_tipos <- function(spec) {
  m <- net_procedures(spec)
  c(stats::setNames(vapply(m, function(x) if (x == "Haberman") t_("Haberman (residuo ajustado)") else nombre_medida(x), ""), m),
    p = t_("p (unilateral)"), S = t_("Valor S (−log₂ p)"), `Sig.` = t_("Significación"))
}

# Decimales de cada estadístico: las coincidencias son casos (con decimales solo si hay pesos)
med_dig <- function(m, v) switch(m, Haberman = 2, coincidences = if (all(abs(v - round(v)) < 1e-9, na.rm = TRUE)) 0 else 1, expected = 1, 3)

# Una fila por enlace: las dos categorías (con `nombres` = "nombre" o "etiqueta"), cada estadístico, p y S.
# Devuelve NULL si la red no tiene enlaces.
rel_parts <- function(d, net, spec, nombres = "nombre") {
  lk <- net$links
  if (is.null(lk) || !nrow(lk) || !all(c("Source", "Target") %in% names(lk))) return(NULL)
  nd <- nodos_tabla(d, net, spec)
  campo <- if (identical(nombres, "etiqueta")) "etiq" else "ident"
  nom <- function(x) { x <- as.character(x); i <- match(x, nd$id); ifelse(is.na(i), x, nd[[campo]][i]) }
  m <- rel_medidas(spec, lk)
  df <- data.frame(a = nom(lk$Source), b = nom(lk$Target), stringsAsFactors = FALSE)
  for (x in m) df[[x]] <- lk[[medida_columna(x)]]
  df$p <- if ("p(Z)" %in% names(lk)) lk[["p(Z)"]] else NA_real_
  df$s <- s_valor(df$p)
  if (length(m)) df <- df[order(-df[[m[1]]]), , drop = FALSE]
  attr(df, "medidas") <- m
  df
}

rel_df <- function(d, net, spec, tipos = NULL) {
  pr <- rel_parts(d, net, spec, spec$tabla_nombres %||% "nombre")
  if (is.null(pr)) return(NULL)
  if (is.null(tipos)) tipos <- names(rel_tipos(spec))
  df <- data.frame(`Categoría 1` = pr$a, `Categoría 2` = pr$b, check.names = FALSE, stringsAsFactors = FALSE)
  for (m in attr(pr, "medidas")) if (m %in% tipos) df[[nombre_medida(m)]] <- fmt_num(pr[[m]], med_dig(m, pr[[m]]))
  if ("p" %in% tipos) df$p <- fmt_p_tabla(pr$p)
  if ("S" %in% tipos) df$S <- fmt_num(pr$s, 1)
  if ("Sig." %in% tipos) df$`Sig.` <- stars_p(pr$p)
  df
}

rel_reactable <- function(d, net, spec, nombres = "nombre", ocultas = character()) {
  pr <- rel_parts(d, net, spec, nombres)
  if (is.null(pr)) return(NULL)
  m <- attr(pr, "medidas")
  tab <- data.frame(c1 = pr$a, c2 = pr$b, stringsAsFactors = FALSE)
  defs <- list(list(id = "c1", name = t_("Categoría 1"), align = "left", minWidth = 200),
               list(id = "c2", name = t_("Categoría 2"), align = "left", minWidth = 200))
  for (k in seq_along(m)) {
    id <- paste0("m", k); tab[[id]] <- pr[[m[k]]]
    defs[[length(defs) + 1]] <- local({
      dg <- med_dig(m[k], pr[[m[k]]])
      list(id = id, name = nombre_medida(m[k]), tipo = m[k], minWidth = 90, cell = function(v) fmt_num(v, dg))
    })
  }
  tab$cp <- pr$p; tab$cs <- pr$s; tab$cg <- nchar(stars_p(pr$p))
  defs <- c(defs, list(
    list(id = "cp", name = "p", tipo = "p", minWidth = 70, cell = function(v) fmt_p_tabla(v)),
    list(id = "cs", name = "S", tipo = "S", minWidth = 60, cell = function(v) fmt_num(v, 1)),
    list(id = "cg", name = "Sig.", tipo = "Sig.", minWidth = 60, cell = function(v) strrep("*", v))))
  tabla_medidas(tab, defs, rel_tipos(spec), ocultas, orden = if (length(m)) stats::setNames(list("desc"), "m1"))
}

rel_nota <- function(d, net, spec) {
  pr <- rel_parts(d, net, spec)
  if (is.null(pr)) return("")
  paste0(nrow(pr), if (nrow(pr) == 1) t_(" pareja") else t_(" parejas"), t_(" de categorías que coinciden más de lo esperado"),
         if (net_pmax(spec) >= 1) t_(" (sin filtrar por significación)") else paste0(" (p < ", pmax_txt(net_pmax(spec)), ")"),
         if (isTRUE(spec$bonferroni)) t_(", con la corrección de Bonferroni"), ".")
}

frec_tipos <- c(n = "Frecuencia", pct = "Porcentaje")

# Una fila por categoría u opción: variable (o conjunto), categoría (u opción), casos y porcentaje.
# `nombres` = "etiqueta" o "nombre" (el de la variable).
frec_parts <- function(d, net, spec, nombres = "etiqueta") {
  nd <- nodos_tabla(d, net, spec)
  if (is.null(nd)) return(NULL)
  et <- !identical(nombres, "nombre")
  data.frame(grupo = if (et) nd$grupo else nd$grupo_id, opcion = if (et) nd$opcion else nd$opcion_id,
             n = nd$n, pct = nd$pct, stringsAsFactors = FALSE)
}

frec_cab <- function(spec) if (identical(spec$type, "multiple")) c(t_("Conjunto o variable"), t_("Opción")) else c("Variable", t_("Categoría"))

frec_nota <- function(d, net, spec) {
  w <- spec$weight %||% ""
  paste0(t_("Porcentaje sobre el total de casos"),
         if (nzchar(w) && w %in% names(d)) paste0(t_("; frecuencias ponderadas por «"), var_label(d, w), "»"), ".")
}

frec_df <- function(d, net, spec, tipos = NULL) {
  pr <- frec_parts(d, net, spec, spec$tabla_nombres %||% "etiqueta")
  if (is.null(pr)) return(NULL)
  if (is.null(tipos)) tipos <- names(frec_tipos)
  cab <- frec_cab(spec)
  df <- data.frame(check.names = FALSE, stringsAsFactors = FALSE, a = pr$grupo, b = pr$opcion)
  names(df) <- cab
  if (!any(nzchar(pr$grupo))) df[[cab[1]]] <- NULL
  if ("n" %in% tipos) df$`Casos` <- fmt_num(pr$n, if (all(abs(pr$n - round(pr$n)) < 1e-9, na.rm = TRUE)) 0 else 1)
  if ("pct" %in% tipos) df$`%` <- fmt_num(pr$pct, 1)
  df
}

frec_reactable <- function(d, net, spec, nombres = "etiqueta", ocultas = character()) {
  pr <- frec_parts(d, net, spec, nombres)
  if (is.null(pr)) return(NULL)
  cab <- frec_cab(spec)
  tab <- data.frame(c1 = pr$grupo, c2 = pr$opcion, c3 = pr$n, c4 = pr$pct, stringsAsFactors = FALSE)
  dg <- if (all(abs(pr$n - round(pr$n)) < 1e-9, na.rm = TRUE)) 0 else 1
  defs <- list(
    list(id = "c1", name = cab[1], align = "left", minWidth = 150, show = any(nzchar(pr$grupo))),
    list(id = "c2", name = cab[2], align = "left", minWidth = 200),
    list(id = "c3", name = t_("Casos"), tipo = "n", minWidth = 80, cell = function(v) fmt_num(v, dg)),
    list(id = "c4", name = "%", tipo = "pct", minWidth = 70, cell = function(v) fmt_num(v, 1)))
  tabla_medidas(tab, defs, frec_tipos, ocultas)
}

# Correlaciones -----------------------------------------------------------------------------------
# Los nodos son variables y los enlaces, correlaciones: una tabla con cada pareja y otra con los
# descriptivos de cada variable.

# Casos que entran: los completos en todas las variables (por defecto) o los disponibles en cada pareja
cor_casos <- function(d, spec) {
  vars <- intersect(as.character(spec$vars), names(d))
  w <- spec$weight %||% ""
  ok <- if (nzchar(w) && w %in% names(d)) !is.na(d[[w]]) else rep(TRUE, nrow(d))
  m <- as.matrix(!is.na(d[vars])) & ok
  cp <- crossprod(m + 0)
  list(total = nrow(d), completos = sum(rowSums(!m) == 0),
       pares = if (length(vars) > 1) range(cp[upper.tri(cp)]) else c(NA, NA))
}

cor_casos_texto <- function(d, spec) {
  pc <- cor_casos(d, spec)
  if (isTRUE(spec$pairwise) && !identical(cor_metodos_spec(spec)[1], "partial"))
    paste0(t_("Cada correlación usa los casos con datos en sus dos variables (entre "), fmt_int(pc$pares[1]), t_(" y "),
           fmt_int(pc$pares[2]), t_(" de "), fmt_int(pc$total), ").")
  else if (pc$completos == pc$total) paste0(t_("Se han usado los "), fmt_int(pc$total), t_(" casos."))
  else paste0(t_("Se han usado "), fmt_int(pc$completos), t_(" de "), fmt_int(pc$total), t_(" casos: los que tienen datos en todas las variables."))
}

# Medidas que se pueden mostrar u ocultar: la correlación del método principal, sus z, p, S y significación,
# el n de cada pareja (solo «por pares») y, por cada método añadido, su correlación y su p
cor_tipos <- function(spec) {
  m <- cor_metodos_spec(spec)
  c(r = paste0(t_("Correlación ("), cor_metodo_nombre(m[1]), ")"),
    if (isTRUE(spec$pairwise)) c(n = t_("Casos (n)")),
    z = "z", p = "p", S = t_("Valor S (−log₂ p)"), `Sig.` = t_("Significación"),
    if (length(m) > 1) stats::setNames(paste0(vapply(m[-1], cor_metodo_nombre, ""), t_(" (correlación y p)")), m[-1]))
}

cor_nombre_var <- function(d, x, nombres) {
  if (identical(nombres, "etiqueta")) vapply(as.character(x), function(v) if (v %in% names(d)) var_label(d, v) else v, "", USE.NAMES = FALSE)
  else as.character(x)
}

# Una fila por enlace, de mayor a menor correlación en valor absoluto. NULL si la red no tiene enlaces.
cor_parts <- function(d, net, spec, nombres = "nombre") {
  lk <- net$links
  if (is.null(lk) || !nrow(lk) || !all(c("Source", "Target", "value") %in% names(lk))) return(NULL)
  col <- function(k) if (k %in% names(lk)) lk[[k]] else rep(NA_real_, nrow(lk))
  df <- data.frame(a = cor_nombre_var(d, lk$Source, nombres), b = cor_nombre_var(d, lk$Target, nombres),
                   r = lk$value, n = col("n"), z = col("z"), p = col("p"), stringsAsFactors = FALSE)
  df$s <- s_valor(df$p)
  m <- cor_metodos_spec(spec)
  for (x in m[-1]) { df[[x]] <- col(x); df[[paste0("p_", x)]] <- col(paste0("p(", x, ")")) }
  df <- df[order(-abs(df$r)), , drop = FALSE]
  attr(df, "metodos") <- m
  df
}

cor_df <- function(d, net, spec, tipos = NULL) {
  pr <- cor_parts(d, net, spec, spec$tabla_nombres %||% "nombre")
  if (is.null(pr)) return(NULL)
  if (is.null(tipos)) tipos <- names(cor_tipos(spec))
  m <- attr(pr, "metodos")
  df <- data.frame(`Variable 1` = pr$a, `Variable 2` = pr$b, check.names = FALSE, stringsAsFactors = FALSE)
  if ("r" %in% tipos) df$`Correlación` <- fmt_num(pr$r, 3)
  if ("n" %in% tipos && any(!is.na(pr$n))) df$n <- fmt_int(pr$n)
  if ("z" %in% tipos) df$z <- fmt_num(pr$z, 2)
  if ("p" %in% tipos) df$p <- fmt_p_tabla(pr$p)
  if ("S" %in% tipos) df$S <- fmt_num(pr$s, 1)
  if ("Sig." %in% tipos) df$`Sig.` <- stars_p(pr$p)
  for (x in m[-1]) if (x %in% tipos) {
    df[[cor_metodo_nombre(x)]] <- fmt_num(pr[[x]], 3)
    df[[paste0("p (", cor_metodo_nombre(x), ")")]] <- fmt_p_tabla(pr[[paste0("p_", x)]])
  }
  df
}

cor_reactable <- function(d, net, spec, nombres = "nombre", ocultas = character()) {
  pr <- cor_parts(d, net, spec, nombres)
  if (is.null(pr)) return(NULL)
  m <- attr(pr, "metodos")
  tab <- data.frame(c1 = pr$a, c2 = pr$b, cr = pr$r, cn = pr$n, cz = pr$z, cp = pr$p, cs = pr$s,
                    cg = nchar(stars_p(pr$p)), stringsAsFactors = FALSE)
  defs <- list(
    list(id = "c1", name = t_("Variable 1"), align = "left", minWidth = 180),
    list(id = "c2", name = t_("Variable 2"), align = "left", minWidth = 180),
    list(id = "cr", name = t_("Correlación"), tipo = "r", minWidth = 100, cell = function(v) fmt_num(v, 3)),
    list(id = "cn", name = "n", tipo = "n", minWidth = 60, show = any(!is.na(pr$n)), cell = function(v) fmt_int(v)),
    list(id = "cz", name = "z", tipo = "z", minWidth = 60, cell = function(v) fmt_num(v, 2)),
    list(id = "cp", name = "p", tipo = "p", minWidth = 70, cell = function(v) fmt_p_tabla(v)),
    list(id = "cs", name = "S", tipo = "S", minWidth = 60, cell = function(v) fmt_num(v, 1)),
    list(id = "cg", name = "Sig.", tipo = "Sig.", minWidth = 60, cell = function(v) strrep("*", v)))
  for (k in seq_along(m)[-1]) {
    ir <- paste0("x", k); ip <- paste0("y", k)
    tab[[ir]] <- pr[[m[k]]]; tab[[ip]] <- pr[[paste0("p_", m[k])]]
    defs <- c(defs, list(
      list(id = ir, name = cor_metodo_nombre(m[k]), tipo = m[k], minWidth = 90, cell = function(v) fmt_num(v, 3)),
      list(id = ip, name = paste0("p (", cor_metodo_nombre(m[k]), ")"), tipo = m[k], minWidth = 90, cell = function(v) fmt_p_tabla(v))))
  }
  tabla_medidas(tab, defs, cor_tipos(spec), ocultas)
}

cor_nota <- function(d, net, spec) {
  pr <- cor_parts(d, net, spec)
  if (is.null(pr)) return("")
  paste0(nrow(pr), if (nrow(pr) == 1) t_(" pareja") else t_(" parejas"), t_(" de variables correlacionadas"),
         if (net_pmax(spec) >= 1) t_(" (sin filtrar por significación)") else paste0(" (p < ", pmax_txt(net_pmax(spec)), ")"),
         if (isTRUE(spec$bonferroni)) t_(", con la corrección de Bonferroni"), ". ",
         t_("Los enlaces salen de la correlación de "), cor_metodo_nombre(attr(pr, "metodos")[1]), ". ", cor_casos_texto(d, spec))
}

desc_tipos <- c(n = "Casos (n)", media = "Media", sd = "Desviación típica", min = "Mínimo", max = "Máximo")

# Una fila por variable (nodo): casos, media, desviación típica, mínimo y máximo, como los calculó la red
desc_parts <- function(d, net, spec, nombres = "etiqueta") {
  nd <- net$nodes
  if (is.null(nd) || !nrow(nd)) return(NULL)
  id <- as.character(nd[[net$options$nodeName %||% "nombre"]] %||% rownames(nd))
  fc <- intersect(c("frecuencia", "frequency"), names(nd))[1]
  col <- function(k) if (!is.na(k) && k %in% names(nd)) as.numeric(nd[[k]]) else rep(NA_real_, length(id))
  data.frame(variable = cor_nombre_var(d, id, nombres), n = col(fc), media = col("mean"), sd = col("std"),
             min = col("min"), max = col("max"), stringsAsFactors = FALSE)
}

desc_nota <- function(d, net, spec) {
  w <- spec$weight %||% ""
  paste0(if (nzchar(w) && w %in% names(d)) paste0(t_("Medias y desviaciones típicas ponderadas por «"), var_label(d, w), "». "),
         cor_casos_texto(d, spec))
}

desc_df <- function(d, net, spec, tipos = NULL) {
  pr <- desc_parts(d, net, spec, spec$tabla_nombres %||% "etiqueta")
  if (is.null(pr)) return(NULL)
  if (is.null(tipos)) tipos <- names(desc_tipos)
  df <- data.frame(Variable = pr$variable, stringsAsFactors = FALSE)
  if ("n" %in% tipos) df$n <- fmt_num(pr$n, if (all(abs(pr$n - round(pr$n)) < 1e-9, na.rm = TRUE)) 0 else 1)
  if ("media" %in% tipos) df$Media <- fmt_num(pr$media, 2)
  if ("sd" %in% tipos) df$`Desv. típica` <- fmt_num(pr$sd, 2)
  if ("min" %in% tipos) df$`Mínimo` <- fmt_num(pr$min, 2)
  if ("max" %in% tipos) df$`Máximo` <- fmt_num(pr$max, 2)
  df
}

desc_reactable <- function(d, net, spec, nombres = "etiqueta", ocultas = character()) {
  pr <- desc_parts(d, net, spec, nombres)
  if (is.null(pr)) return(NULL)
  dg <- if (all(abs(pr$n - round(pr$n)) < 1e-9, na.rm = TRUE)) 0 else 1
  tab <- data.frame(c1 = pr$variable, c2 = pr$n, c3 = pr$media, c4 = pr$sd, c5 = pr$min, c6 = pr$max, stringsAsFactors = FALSE)
  defs <- list(
    list(id = "c1", name = "Variable", align = "left", minWidth = 220),
    list(id = "c2", name = "n", tipo = "n", minWidth = 70, cell = function(v) fmt_num(v, dg)),
    list(id = "c3", name = t_("Media"), tipo = "media", minWidth = 80, cell = function(v) fmt_num(v, 2)),
    list(id = "c4", name = t_("Desv. típica"), tipo = "sd", minWidth = 90, cell = function(v) fmt_num(v, 2)),
    list(id = "c5", name = t_("Mínimo"), tipo = "min", minWidth = 80, cell = function(v) fmt_num(v, 2)),
    list(id = "c6", name = t_("Máximo"), tipo = "max", minWidth = 80, cell = function(v) fmt_num(v, 2)))
  tabla_medidas(tab, defs, desc_tipos, ocultas)
}

# Proveedores de tabla ---------------------------------------------------------------------
# Cada tabla de Analizar se describe con una lista; el módulo (mod_redes.R) y refresh_results() solo
# usan esto, así que añadir una tabla nueva es añadir un proveedor y registrarlo en tabla_proveedores():
#   type               tipo o tipos de análisis a los que acompaña (puede haber varias tablas por tipo)
#   titulo, resultado  encabezado sobre la tabla y prefijo del título del resultado guardado
#   tipos              medidas que se pueden mostrar u ocultar (id → texto de la casilla); si depende de
#                      la receta, una función(spec) (véase tipos_prov())
#   opts(input)        opciones propias leídas de la interfaz (lista; vacía si no hay)
#   ui_extra(ns, op)   controles propios (o NULL) y hint(op), el texto de ayuda
#   build(d, net, spec, op, ocultas)  → list(widget, note, ids): la tabla ordenable, la nota
#                      que va debajo y, por medida, los ids de sus columnas
#   df(d, net, spec, tipos)           → data.frame de texto para informes (NULL si no se puede)
#   nota(d, net, spec)                texto que acompaña a la tabla guardada
#   spec_extra(op, tipos)             campos que se añaden a la receta al guardar (siempre `tabla`, la clave)
#   tipos_spec(spec)                  medidas guardadas en la receta (NULL = todas)
#   vacio                             aviso si no hay tabla
tabla_proveedores <- function() {
  l <- list(margenes = prov_margenes(), coeficientes = prov_coeficientes(), asociaciones = prov_loglineal(),
            relaciones = prov_relaciones(), frecuencias = prov_frecuencias(),
            correlaciones = prov_correlaciones(), descriptivos = prov_descriptivos())
  l <- c(l, proveedores_scat(), proveedores_arbol(), proveedores_sem())
  Map(function(p, k) c(p, list(clave = k)), l, names(l))
}

# Las medidas que se pueden mostrar u ocultar en una tabla, según la receta del análisis
tipos_prov <- function(pv, spec) if (is.function(pv$tipos)) pv$tipos(spec) else pv$tipos

# Las tablas de un tipo de análisis (la primera es la de por defecto)
tablas_de <- function(type) Filter(function(p) type %in% p$type, tabla_proveedores())

# La tabla `clave` de un tipo; sin clave (resultados guardados antes de que hubiera varias), la primera.
tabla_proveedor <- function(type, clave = NULL) {
  l <- tablas_de(type %||% "")
  if (!length(l)) return(NULL)
  if (length(clave) == 1 && clave %in% names(l)) l[[clave]] else l[[1]]
}

prov_margenes <- function() list(
  type = "regresion",
  titulo = t_("Efectos marginales"), resultado = t_("Efectos marginales"), tipos = margins_tipos,
  opts = function(input) list(contrast = input$margins_contrast %||% "gw", vs = !isFALSE(input$margins_vs)),
  ui_extra = function(ns, op) shiny::tagList(
    shiny::radioButtons(ns("margins_contrast"), t_("Efectos respecto a"), inline = TRUE,
      choices = t_n(c("La media (ponderada)" = "gw", "La primera categoría" = "base")), selected = op$contrast),
    shiny::conditionalPanel("input.margins_contrast == 'base'", ns = ns,
      shiny::checkboxInput(ns("margins_vs"), t_("Indicar la categoría base («vs.»)"), value = op$vs))),
  hint = function(op) paste0(
    if (identical(op$contrast, "base"))
      t_("Diferencia de cada categoría con la primera de su variable («vs.»); en las numéricas, el cambio por cada unidad. ")
    else t_("Cambio medio en la variable explicada al pasar de la media (ponderada, si hay pesos) a cada categoría (o por cada unidad de una numérica). "),
    t_("Pulsa el título de una columna para ordenar de menor a mayor, y otra vez para el sentido contrario. * p < 0,05, ** p < 0,01, *** p < 0,001.")),
  build = function(d, net, spec, op, ocultas) margins_reactable(d, net, spec, contrast = op$contrast, ocultas = ocultas, vs = op$vs),
  df = function(d, net, spec, tipos) margins_df(d, net, spec, tipos = tipos, contrast = spec$margins_contrast %||% "gw",
                                                vs = !isFALSE(spec$margins_vs)),
  nota = function(d, net, spec) margins_note(margins_parts(d, net, spec, spec$margins_contrast %||% "gw")) %||% "",
  spec_extra = function(op, tipos) list(tabla = "margenes", margins_cols = tipos, margins_contrast = op$contrast, margins_vs = op$vs),
  tipos_spec = function(spec) spec$margins_cols,
  vacio = t_("No se ha podido preparar la tabla."))

prov_coeficientes <- function() list(
  type = "regresion",
  titulo = t_("Coeficientes de los modelos"), resultado = t_("Coeficientes"), tipos = coef_tipos,
  opts = function(input) list(),
  ui_extra = function(ns, op) NULL,
  hint = function(op) paste0(
    t_("Coeficiente b de cada variable en la regresión (lineal para las numéricas, logística para las dicotómicas), sin la constante. "),
    t_("Con el modelo logístico, e^b es la odds ratio. El valor S es −log₂(p): cuántos «caras seguidas» sorprenderían tanto como "),
    t_("ese resultado si no hubiera efecto (p = 0,05 equivale a S ≈ 4,3; p = 0,001, a S ≈ 10). "),
    t_("Pulsa el título de una columna para ordenar. * p < 0,05, ** p < 0,01, *** p < 0,001.")),
  build = function(d, net, spec, op, ocultas) {
    r <- coef_reactable(d, net, spec, ocultas = ocultas)
    if (!is.null(r)) r$note <- coef_nota(d, net, spec)
    r
  },
  df = function(d, net, spec, tipos) coef_df(d, net, spec, tipos),
  nota = function(d, net, spec) coef_nota(d, net, spec),
  spec_extra = function(op, tipos) list(tabla = "coeficientes", tabla_cols = tipos),
  tipos_spec = function(spec) spec$tabla_cols,
  vacio = t_("No se han podido preparar los coeficientes: hace falta una versión más reciente de netCoin."))

# Opciones comunes de las tablas de categorías o variables: nombres de las variables o etiquetas
nombres_ui <- function(id, ns, op, label = t_("Nombres de las categorías")) shiny::radioButtons(ns(id), label, inline = TRUE,
  choices = t_n(c("Nombres de las variables" = "nombre", "Etiquetas" = "etiqueta")), selected = op$nombres)

prov_correlaciones <- function() list(
  type = "correlaciones",
  titulo = t_("Relaciones entre variables"), resultado = t_("Relaciones"), tipos = cor_tipos,
  opts = function(input) list(nombres = input$tabla_nombres_correlaciones %||% "nombre"),
  ui_extra = function(ns, op) nombres_ui("tabla_nombres_correlaciones", ns, op, t_("Nombres de las variables")),
  hint = function(op) paste0(
    t_("Cada fila es un enlace de la red: la correlación entre dos variables, de mayor a menor en valor absoluto. "),
    t_("La p es la probabilidad de encontrar una correlación así de grande por azar si no hubiera relación, y S = −log₂(p): "),
    t_("p = 0,05 equivale a S ≈ 4,3 y p = 0,001, a S ≈ 10. Pulsa el título de una columna para ordenar. "),
    "* p < 0,05, ** p < 0,01, *** p < 0,001."),
  build = function(d, net, spec, op, ocultas) {
    r <- cor_reactable(d, net, spec, nombres = op$nombres, ocultas = ocultas)
    if (!is.null(r)) r$note <- cor_nota(d, net, spec)
    r
  },
  df = function(d, net, spec, tipos) cor_df(d, net, spec, tipos),
  nota = function(d, net, spec) cor_nota(d, net, spec),
  spec_extra = function(op, tipos) list(tabla = "correlaciones", tabla_cols = tipos, tabla_nombres = op$nombres),
  tipos_spec = function(spec) spec$tabla_cols,
  vacio = t_("No hay correlaciones que mostrar: la red no tiene enlaces."))

prov_descriptivos <- function() list(
  type = "correlaciones",
  titulo = t_("Descriptivos de las variables"), resultado = t_("Descriptivos"), tipos = desc_tipos,
  opts = function(input) list(nombres = input$tabla_nombres_descriptivos %||% "etiqueta"),
  ui_extra = function(ns, op) nombres_ui("tabla_nombres_descriptivos", ns, op, t_("Nombres de las variables")),
  hint = function(op) paste0(
    t_("Casos, media, desviación típica, mínimo y máximo de cada variable, tal como entran en las correlaciones "),
    t_("(con pesos, medias y desviaciones ponderadas). Pulsa el título de una columna para ordenar.")),
  build = function(d, net, spec, op, ocultas) {
    r <- desc_reactable(d, net, spec, nombres = op$nombres, ocultas = ocultas)
    if (!is.null(r)) r$note <- desc_nota(d, net, spec)
    r
  },
  df = function(d, net, spec, tipos) desc_df(d, net, spec, tipos),
  nota = function(d, net, spec) desc_nota(d, net, spec),
  spec_extra = function(op, tipos) list(tabla = "descriptivos", tabla_cols = tipos, tabla_nombres = op$nombres),
  tipos_spec = function(spec) spec$tabla_cols,
  vacio = t_("No hay descriptivos que mostrar."))

prov_relaciones <- function() list(
  type = c("coincidencias", "multiple"),
  titulo = t_("Relaciones entre categorías"), resultado = t_("Relaciones"), tipos = rel_tipos,
  opts = function(input) list(nombres = input$tabla_nombres_relaciones %||% "nombre"),
  ui_extra = function(ns, op) nombres_ui("tabla_nombres_relaciones", ns, op),
  hint = function(op) paste0(
    t_("Cada fila es un enlace de la red: dos categorías (u opciones) que aparecen juntas más de lo esperado si fueran independientes. "),
    t_("Haberman es el residuo tipificado ajustado: cuanto mayor, más coinciden de lo esperado. La p es la probabilidad "),
    t_("(unilateral) de que coincidan tanto o más solo por azar, y S = −log₂(p): p = 0,05 equivale a S ≈ 4,3 y p = 0,001, a S ≈ 10. "),
    t_("Pulsa el título de una columna para ordenar. * p < 0,05, ** p < 0,01, *** p < 0,001.")),
  build = function(d, net, spec, op, ocultas) {
    r <- rel_reactable(d, net, spec, nombres = op$nombres, ocultas = ocultas)
    if (!is.null(r)) r$note <- rel_nota(d, net, spec)
    r
  },
  df = function(d, net, spec, tipos) rel_df(d, net, spec, tipos),
  nota = function(d, net, spec) rel_nota(d, net, spec),
  spec_extra = function(op, tipos) list(tabla = "relaciones", tabla_cols = tipos, tabla_nombres = op$nombres),
  tipos_spec = function(spec) spec$tabla_cols,
  vacio = t_("No hay relaciones que mostrar: la red no tiene enlaces."))

prov_frecuencias <- function() list(
  type = c("coincidencias", "multiple"),
  titulo = t_("Frecuencias"), resultado = t_("Frecuencias"), tipos = frec_tipos,
  opts = function(input) list(nombres = input$tabla_nombres_frecuencias %||% "etiqueta"),
  ui_extra = function(ns, op) nombres_ui("tabla_nombres_frecuencias", ns, op),
  hint = function(op) paste0(
    t_("Cuántos casos tienen cada categoría (o marcan cada opción) y qué porcentaje del total son. "),
    t_("Con pesos, las frecuencias son ponderadas. Pulsa el título de una columna para ordenar.")),
  build = function(d, net, spec, op, ocultas) {
    r <- frec_reactable(d, net, spec, nombres = op$nombres, ocultas = ocultas)
    if (!is.null(r)) r$note <- frec_nota(d, net, spec)
    r
  },
  df = function(d, net, spec, tipos) frec_df(d, net, spec, tipos),
  nota = function(d, net, spec) frec_nota(d, net, spec),
  spec_extra = function(op, tipos) list(tabla = "frecuencias", tabla_cols = tipos, tabla_nombres = op$nombres),
  tipos_spec = function(spec) spec$tabla_cols,
  vacio = t_("No hay frecuencias que mostrar."))

prov_loglineal <- function() list(
  type = "loglineal",
  titulo = t_("Asociaciones del modelo"), resultado = t_("Asociaciones"), tipos = loglin_tipos,
  opts = function(input) list(),
  ui_extra = function(ns, op) NULL,
  hint = function(op) paste0(
    t_("Cada fila es un enlace de la red: cuánto más frecuentes son juntas las categorías de lo que se espera "),
    t_("teniendo en cuenta el resto de variables (efecto λ del modelo log-lineal; negativo si se dan menos de lo esperado, "),
    t_("algo que solo sale si se piden también las asociaciones negativas). El valor S es −log₂(p): "),
    t_("p = 0,05 equivale a S ≈ 4,3 y p = 0,001, a S ≈ 10. Pulsa el título de una columna para ordenar. "),
    "* p < 0,05, ** p < 0,01, *** p < 0,001."),
  build = function(d, net, spec, op, ocultas) {
    r <- loglin_reactable(net, ocultas = ocultas)
    if (!is.null(r)) r$note <- loglin_ajuste(net)
    r
  },
  df = function(d, net, spec, tipos) loglin_df(net, tipos),
  nota = function(d, net, spec) loglin_ajuste(net),
  spec_extra = function(op, tipos) list(tabla = "asociaciones", tabla_cols = tipos),
  tipos_spec = function(spec) spec$tabla_cols,
  vacio = t_("No hay asociaciones que mostrar: la red no tiene enlaces."))
