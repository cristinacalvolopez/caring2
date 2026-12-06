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
# `ocultas` son las medidas que no se muestran al dibujarla. Devuelve el widget y, por medida, los
# ids de sus columnas (para mostrarlas u ocultarlas desde el navegador sin redibujar).
tabla_medidas <- function(tab, defs, tipos, ocultas = character(), orden = NULL, pagina = 50) {
  cols <- lapply(defs, function(df) reactable::colDef(
    name = df$name, align = df$align %||% "right", minWidth = df$minWidth %||% 80, sortNALast = TRUE,
    show = isTRUE(df$show %||% TRUE) && !(df$tipo %||% "") %in% ocultas, cell = df$cell))
  names(cols) <- vapply(defs, `[[`, "", "id")
  widget <- reactable::reactable(tab, columns = cols, defaultSorted = orden,
    sortable = TRUE, pagination = nrow(tab) > pagina, defaultPageSize = pagina, compact = TRUE, striped = TRUE,
    highlight = TRUE, language = reactable_es(),
    defaultColDef = reactable::colDef(headerStyle = list(whiteSpace = "nowrap")))
  tp <- vapply(defs, function(df) df$tipo %||% "", "")
  id <- vapply(defs, `[[`, "", "id")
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
  paste0("Ajuste del modelo: L² = ", fmt_num(as.numeric(m[2])), ", gl = ", m[3], ", ", p_txt(as.numeric(m[4])), ".")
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
    list(id = "c1", name = "Asociación", align = "left", minWidth = 260),
    list(id = "c2", name = "Orden", minWidth = 60, show = any(pr$orden > 2)),
    list(id = "c3", name = "Efecto (λ)", tipo = "Efecto", cell = function(v) fmt_num(v, 3)),
    list(id = "c4", name = "Error estándar", tipo = "EE", minWidth = 100, cell = function(v) fmt_num(v, 3)),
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
                "S" = "Valor S (−log₂ p)", "IC" = "Intervalo de confianza 95 %", "OR" = "Odds ratio (e^b)",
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
    nom <- if (!is.null(obj) && nrow(obj)) unique(reg_dep_label(d, spec, obj$Target, fam))[1] else paste("Modelo", e)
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
  if ("IC" %in% tipos) df$`IC 95 %` <- paste0("[", fmt_num(pr$lo, 3), "; ", fmt_num(pr$hi, 3), "]")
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
    list(id = "c1", name = "Variable explicada", align = "left", minWidth = 150, show = length(unique(pr$explicada)) > 1),
    list(id = "c2", name = "Variable", align = "left", minWidth = 200),
    list(id = "c3", name = "b", tipo = "b", minWidth = 70, cell = function(v) fmt_num(v, 3)),
    list(id = "c4", name = "Error estándar", tipo = "EE", minWidth = 100, cell = function(v) fmt_num(v, 3)),
    list(id = "c5", name = "t / z", tipo = "est", minWidth = 60, cell = function(v) fmt_num(v, 2)),
    list(id = "c6", name = "p", tipo = "p", minWidth = 70, cell = function(v) fmt_p_tabla(v)),
    list(id = "c7", name = "S", tipo = "S", minWidth = 60, cell = function(v) fmt_num(v, 1)),
    list(id = "c8", name = "IC 95 % inf.", tipo = "IC", minWidth = 90, cell = function(v) fmt_num(v, 3)),
    list(id = "c9", name = "IC 95 % sup.", tipo = "IC", minWidth = 90, cell = function(v) fmt_num(v, 3)),
    list(id = "c10", name = "Odds ratio", tipo = "OR", minWidth = 90, show = any(!is.na(pr$or)),
         cell = function(v) if (is.na(v)) "" else fmt_num(v, 3)),
    list(id = "c11", name = "Sig.", tipo = "Sig.", minWidth = 60, cell = function(v) strrep("*", v)))
  tabla_medidas(tab, defs, coef_tipos, ocultas)
}

# Proveedores de tabla ---------------------------------------------------------------------
# Cada tabla de Analizar se describe con una lista; el módulo (mod_redes.R) y refresh_results() solo
# usan esto, así que añadir una tabla nueva es añadir un proveedor y registrarlo en tabla_proveedores():
#   type               tipo de análisis al que acompaña (puede haber varias tablas por tipo)
#   titulo, resultado  encabezado sobre la tabla y prefijo del título del resultado guardado
#   tipos              medidas que se pueden mostrar u ocultar (id → texto de la casilla)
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
  l <- list(margenes = prov_margenes(), coeficientes = prov_coeficientes(), asociaciones = prov_loglineal())
  Map(function(p, k) c(p, list(clave = k)), l, names(l))
}

# Las tablas de un tipo de análisis (la primera es la de por defecto)
tablas_de <- function(type) Filter(function(p) identical(p$type, type), tabla_proveedores())

# La tabla `clave` de un tipo; sin clave (resultados guardados antes de que hubiera varias), la primera.
tabla_proveedor <- function(type, clave = NULL) {
  l <- tablas_de(type %||% "")
  if (!length(l)) return(NULL)
  if (length(clave) == 1 && clave %in% names(l)) l[[clave]] else l[[1]]
}

prov_margenes <- function() list(
  type = "regresion",
  titulo = "Efectos marginales", resultado = "Efectos marginales", tipos = margins_tipos,
  opts = function(input) list(contrast = input$margins_contrast %||% "gw", vs = !isFALSE(input$margins_vs)),
  ui_extra = function(ns, op) shiny::tagList(
    shiny::radioButtons(ns("margins_contrast"), "Efectos respecto a", inline = TRUE,
      choices = c("La media (ponderada)" = "gw", "La primera categoría" = "base"), selected = op$contrast),
    shiny::conditionalPanel("input.margins_contrast == 'base'", ns = ns,
      shiny::checkboxInput(ns("margins_vs"), "Indicar la categoría base («vs.»)", value = op$vs))),
  hint = function(op) paste0(
    if (identical(op$contrast, "base"))
      "Diferencia de cada categoría con la primera de su variable («vs.»); en las numéricas, el cambio por cada unidad. "
    else "Cambio medio en la variable explicada al pasar de la media (ponderada, si hay pesos) a cada categoría (o por cada unidad de una numérica). ",
    "Pulsa el título de una columna para ordenar de menor a mayor, y otra vez para el sentido contrario. * p < 0,05, ** p < 0,01, *** p < 0,001."),
  build = function(d, net, spec, op, ocultas) margins_reactable(d, net, spec, contrast = op$contrast, ocultas = ocultas, vs = op$vs),
  df = function(d, net, spec, tipos) margins_df(d, net, spec, tipos = tipos, contrast = spec$margins_contrast %||% "gw",
                                                vs = !isFALSE(spec$margins_vs)),
  nota = function(d, net, spec) margins_note(margins_parts(d, net, spec, spec$margins_contrast %||% "gw")) %||% "",
  spec_extra = function(op, tipos) list(tabla = "margenes", margins_cols = tipos, margins_contrast = op$contrast, margins_vs = op$vs),
  tipos_spec = function(spec) spec$margins_cols,
  vacio = "No se ha podido preparar la tabla.")

prov_coeficientes <- function() list(
  type = "regresion",
  titulo = "Coeficientes de los modelos", resultado = "Coeficientes", tipos = coef_tipos,
  opts = function(input) list(),
  ui_extra = function(ns, op) NULL,
  hint = function(op) paste0(
    "Coeficiente b de cada variable en la regresión (lineal para las numéricas, logística para las dicotómicas), sin la constante. ",
    "Con el modelo logístico, e^b es la odds ratio. El valor S es −log₂(p): cuántos «caras seguidas» sorprenderían tanto como ",
    "ese resultado si no hubiera efecto (p = 0,05 equivale a S ≈ 4,3; p = 0,001, a S ≈ 10). ",
    "Pulsa el título de una columna para ordenar. * p < 0,05, ** p < 0,01, *** p < 0,001."),
  build = function(d, net, spec, op, ocultas) {
    r <- coef_reactable(d, net, spec, ocultas = ocultas)
    if (!is.null(r)) r$note <- coef_nota(d, net, spec)
    r
  },
  df = function(d, net, spec, tipos) coef_df(d, net, spec, tipos),
  nota = function(d, net, spec) coef_nota(d, net, spec),
  spec_extra = function(op, tipos) list(tabla = "coeficientes", tabla_cols = tipos),
  tipos_spec = function(spec) spec$tabla_cols,
  vacio = "No se han podido preparar los coeficientes: hace falta una versión más reciente de netCoin.")

prov_loglineal <- function() list(
  type = "loglineal",
  titulo = "Asociaciones del modelo", resultado = "Asociaciones", tipos = loglin_tipos,
  opts = function(input) list(),
  ui_extra = function(ns, op) NULL,
  hint = function(op) paste0(
    "Cada fila es un enlace de la red: cuánto más frecuentes son juntas las categorías de lo que se espera ",
    "teniendo en cuenta el resto de variables (efecto λ del modelo log-lineal). El valor S es −log₂(p): ",
    "p = 0,05 equivale a S ≈ 4,3 y p = 0,001, a S ≈ 10. Pulsa el título de una columna para ordenar. ",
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
  vacio = "No hay asociaciones que mostrar: la red no tiene enlaces.")
