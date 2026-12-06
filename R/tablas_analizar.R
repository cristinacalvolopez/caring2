# Tablas del paso Analizar -----------------------------------------------------------------
# Tabla de asociaciones del modelo log-lineal (netCoin::logCoin): una fila por cada enlace de la red.

# Medidas que se pueden mostrar u ocultar (nombre interno → texto del control)
loglin_tipos <- c("Efecto" = "Efecto (λ)", "EE" = "Error estándar", "z" = "z", "p" = "p", "Sig." = "Significación")

# Texto del ajuste del modelo (L², grados de libertad y p) que logCoin deja en la nota de la red.
loglin_ajuste <- function(net) {
  nota <- net$options$note
  if (is.null(nota) || !length(nota)) return("")
  nota <- gsub("<[^>]+>", " ", paste(nota, collapse = " "))
  m <- regmatches(nota, regexec("L2=\\s*([-0-9.e+]+);\\s*d\\.f\\.=\\s*([0-9]+);\\s*p\\(>X\\^2\\)=\\s*([0-9][-0-9.e+]*[0-9]|[0-9])", nota))[[1]]
  if (length(m) < 4) return("")
  paste0("Ajuste del modelo: L² = ", fmt_num(as.numeric(m[2])), ", gl = ", m[3], ", ", p_txt(as.numeric(m[4])), ".")
}

# Una fila por enlace: asociación (categorías unidas), orden, efecto, error estándar, z y p.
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
  df[order(-df$efecto), , drop = FALSE]
}

stars_p <- function(p) ifelse(is.na(p), "", ifelse(p < .001, "***", ifelse(p < .01, "**", ifelse(p < .05, "*", ""))))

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
  if ("p" %in% tipos) df$p <- ifelse(is.na(pr$p), "", ifelse(pr$p < .001, "< 0,001", fmt_num(pr$p, 3)))
  if ("Sig." %in% tipos) df$`Sig.` <- stars_p(pr$p)
  df
}

# La misma tabla ordenable (reactable): detrás de cada celda queda el número, para ordenar bien.
# `ocultas` son las medidas (loglin_tipos) que no se muestran al dibujarla.
loglin_reactable <- function(net, ocultas = character()) {
  pr <- loglin_parts(net)
  if (is.null(pr)) return(NULL)
  tab <- data.frame(c1 = pr$aso, c2 = pr$orden, c3 = pr$efecto, c4 = pr$ee, c5 = pr$z, c6 = pr$p,
                    c7 = nchar(stars_p(pr$p)), stringsAsFactors = FALSE)
  med <- function(nombre, tipo, fmt, mw = 80) reactable::colDef(
    name = nombre, align = "right", minWidth = mw, sortNALast = TRUE, show = !tipo %in% ocultas, cell = fmt)
  cols <- list(
    c1 = reactable::colDef(name = "Asociación", minWidth = 260),
    c2 = reactable::colDef(name = "Orden", align = "right", minWidth = 60, show = any(pr$orden > 2)),
    c3 = med("Efecto (λ)", "Efecto", function(v) fmt_num(v, 3)),
    c4 = med("Error estándar", "EE", function(v) fmt_num(v, 3), 100),
    c5 = med("z", "z", function(v) fmt_num(v, 2), 60),
    c6 = med("p", "p", function(v) if (is.na(v)) "" else if (v < .001) "< 0,001" else fmt_num(v, 3), 70),
    c7 = med("Sig.", "Sig.", function(v) strrep("*", v), 60))
  widget <- reactable::reactable(tab, columns = cols, defaultSorted = list(c3 = "desc"),
    sortable = TRUE, pagination = nrow(tab) > 50, defaultPageSize = 50, compact = TRUE, striped = TRUE, highlight = TRUE,
    language = reactable_es(), defaultColDef = reactable::colDef(headerStyle = list(whiteSpace = "nowrap")))
  list(widget = widget, n = nrow(tab),
       # id de columna de cada medida, para mostrarlas u ocultarlas desde el navegador
       ids = c(Efecto = "c3", EE = "c4", z = "c5", p = "c6", `Sig.` = "c7"))
}
