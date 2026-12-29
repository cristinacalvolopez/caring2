# Análisis exploratorio --------------------------------------------------------------
# Cada función devuelve una lista con:
#   title, subtitle, table (data.frame ya formateado), stats (texto), plot (ggplot)

caring_blue <- "#236CDB"
caring_palette <- c("#1F77B4", "#FF7F0E", "#2CA02C", "#D62728", "#9467BD",
                    "#8C564B", "#E377C2", "#7F7F7F", "#BCBD22", "#17BECF")

# Paletas de los gráficos ------------------------------------------------------------------------
# main: color de los gráficos de una sola serie; light/dark: tonos de apoyo; low: inicio de
# los degradados; colors: series. La activa se elige con with_palette() (por defecto, netCoin).
chart_palettes <- list(
  netcoin = list(nombre = "netCoin (por defecto)", main = "#236CDB", light = "#CBDEFB", dark = "#1257C2", low = "#EAF2FE",
                 colors = caring_palette),
  azules = list(nombre = "Azules", main = "#1F5FC4", light = "#C9DAF5", dark = "#0B3D91", low = "#EEF4FE",
                colors = c("#0B3D91", "#1F5FC4", "#3D85E0", "#73A8EE", "#A9C8F5", "#5B6C8F", "#26457A", "#8FB4E8")),
  calidos = list(nombre = "Cálidos", main = "#E4572E", light = "#F9D3C5", dark = "#A3361A", low = "#FDF0EA",
                 colors = c("#E4572E", "#F3A712", "#A3361A", "#F7C873", "#C2185B", "#FF8A65", "#8D4004", "#FFD54F")),
  verdes = list(nombre = "Verdes", main = "#2E8B57", light = "#CBE8D6", dark = "#1B5E3A", low = "#EEF7F1",
                colors = c("#1B5E3A", "#2E8B57", "#66BB6A", "#A5D6A7", "#00897B", "#8BC34A", "#33691E", "#4DB6AC")),
  pastel = list(nombre = "Pastel", main = "#7BA7D9", light = "#DCE8F6", dark = "#4F7CB0", low = "#F3F7FC",
                colors = c("#7BA7D9", "#F4A9A8", "#9ED8B4", "#F9D58B", "#C3A6E0", "#8FD3DA", "#F7B98B", "#C9C9C9")),
  grises = list(nombre = "Escala de grises", main = "#555555", light = "#D9D9D9", dark = "#222222", low = "#F2F2F2",
                colors = c("#222222", "#555555", "#888888", "#AAAAAA", "#CCCCCC", "#3D3D3D", "#707070", "#B5B5B5")),
  vivos = list(nombre = "Vivos", main = "#7B2FF7", light = "#E2D1FD", dark = "#4B0FB0", low = "#F5EEFE",
               colors = c("#7B2FF7", "#F72585", "#4CC9F0", "#FFB703", "#06D6A0", "#FB5607", "#3A0CA3", "#8338EC"))
)

active_palette <- function() {
  k <- getOption("caring.palette", "netcoin")
  chart_palettes[[if (k %in% names(chart_palettes)) k else "netcoin"]]
}
pal_main <- function() active_palette()$main
pal_light <- function() active_palette()$light
pal_dark <- function() active_palette()$dark
pal_low <- function() active_palette()$low
pal_colors <- function(n = NULL) { x <- active_palette()$colors; if (is.null(n)) x else rep(x, length.out = n) }

# Colores fijos por categoría ------------------------------------------------------------
# El color de cada categoría (de cada opción, de cada grupo) depende de su posición en el orden
# ORIGINAL de los datos y no del orden en que se muestra: al ordenar por frecuencia cada una
# conserva su color. El orden original va en el atributo `orden_color` del factor; sin él, el
# color sigue la posición actual, como siempre.
anotar_colores <- function(d, vars) {
  for (v in unique(vars[vars %in% names(d)])) if (is.factor(d[[v]])) attr(d[[v]], "orden_color") <- levels(d[[v]])
  d
}
# pasa el orden de colores de `ref` (un factor anotado) a `f`, que se ha construido de nuevo
con_orden_color <- function(f, ref) {
  oc <- attr(ref, "orden_color", exact = TRUE)
  if (!is.null(oc)) attr(f, "orden_color") <- oc
  f
}
# Colores de las categorías de `f`, en el orden en que se muestran (el de sus niveles), para
# scale_fill_manual() y scale_colour_manual(). Sin nombres: ggplot2 4.0 avisa si una paleta con nombres
# no coincide con otros colores fijos de la capa (el contorno de las cajas, el rombo de la media…).
pal_serie <- function(f) {
  lv <- levels(f)
  orig <- unique(c(attr(f, "orden_color", exact = TRUE), lv))
  orig <- orig[!is.na(orig)]
  unname(stats::setNames(pal_colors(length(orig)), orig)[lv])
}

with_palette <- function(pal, expr) {
  old <- options(caring.palette = pal %||% "netcoin")
  on.exit(options(old))
  force(expr)
}

theme_caring <- function(base_size = 13) {
  ggplot2::theme_minimal(base_size = base_size, base_family = "sans") +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      axis.title = ggplot2::element_text(colour = "#333333"),
      axis.text = ggplot2::element_text(colour = "#333333"),
      legend.position = "top",
      legend.title = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(face = "bold"),
      plot.title.position = "plot"
    )
}

weights_of <- function(d, weight) {
  if (is.null(weight) || !nzchar(weight)) return(rep(1, nrow(d)))
  w <- d[[weight]]
  w[is.na(w)] <- 0
  w
}

wq <- function(x, w, probs) {
  ok <- !is.na(x) & w > 0
  x <- x[ok]; w <- w[ok]
  if (!length(x)) return(rep(NA_real_, length(probs)))
  o <- order(x); x <- x[o]; cw <- cumsum(w[o]) / sum(w)
  vapply(probs, function(p) x[which(cw >= p)[1]], numeric(1))
}

wsd <- function(x, w) {
  ok <- !is.na(x) & w > 0
  x <- x[ok]; w <- w[ok]
  if (length(x) < 2) return(NA_real_)
  m <- sum(w * x) / sum(w)
  sqrt(sum(w * (x - m)^2) / (sum(w) - sum(w^2) / sum(w)))
}

fmt_p <- function(p) {
  if (is.na(p)) return("—")
  if (p < 0.001) "< 0,001" else fmt_num(p, 3)
}

# "p = 0,032" o "p < 0,001"
p_txt <- function(p) {
  f <- fmt_p(p)
  if (startsWith(f, "<")) paste("p", f) else paste("p =", f)
}

strength <- function(v) {
  v <- abs(v)
  if (is.na(v)) "" else if (v < 0.1) t_("muy débil") else if (v < 0.3) t_("débil") else if (v < 0.5) t_("moderada") else t_("fuerte")
}

signif_text <- function(p) {
  if (is.na(p)) "" else if (p < 0.05) t_("estadísticamente significativa (p < 0,05)") else t_("no significativa (p ≥ 0,05)")
}

# Textos demasiado largos para una leyenda: se cortan por una palabra y acaban en «…»
acortar <- function(x, maximo = 55) {
  x <- as.character(x)
  largo <- !is.na(x) & nchar(x) > maximo
  x[largo] <- paste0(sub("[[:space:],;:.]+[^[:space:]]*$", "", substr(x[largo], 1, maximo)), "\u2026")
  x
}

wrap_labels <- function(x, width = 18) {
  vapply(x, function(s) paste(strwrap(s, width), collapse = "\n"), character(1))
}

# Prueba χ² de independencia. Sin ponderación: χ² de Pearson. Con ponderación: corrección
# de Rao-Scott (paquete survey), que no depende de la escala de los pesos; el χ² que se
# muestra y la V de Cramér se calculan con los pesos reescalados al número real de casos.
chisq_w <- function(a, b, w = NULL) {
  ok <- !is.na(a) & !is.na(b)
  if (!is.null(w)) ok <- ok & !is.na(w) & w > 0
  a <- droplevels(as.factor(a[ok])); b <- droplevels(as.factor(b[ok]))
  ponderado <- !is.null(w) && length(unique(w[ok])) > 1
  w <- if (is.null(w)) rep(1, length(a)) else w[ok] * sum(ok) / sum(w[ok])
  ct <- stats::xtabs(w ~ a + b)
  if (nlevels(a) < 2 || nlevels(b) < 2) return(list(statistic = NA_real_, df = NA_integer_, p = NA_real_, v = NA_real_, expected = ct, weighted = ponderado))
  pe <- suppressWarnings(stats::chisq.test(ct, correct = FALSE))
  p <- unname(pe$p.value); f <- NULL
  if (ponderado) {
    rs <- tryCatch({
      dd <- data.frame(a = a, b = b, w = w)
      ds <- survey::svydesign(ids = ~1, weights = ~w, data = dd)
      suppressWarnings(survey::svychisq(~a + b, ds, statistic = "F"))
    }, error = function(e) NULL)
    if (!is.null(rs)) { p <- unname(rs$p.value); f <- list(F = unname(rs$statistic), df = unname(rs$parameter)) }
  }
  k <- min(dim(ct)) - 1
  list(statistic = unname(pe$statistic), df = unname(pe$parameter), p = p, f = f,
       v = if (k > 0) sqrt(unname(pe$statistic) / (sum(ct) * k)) else NA_real_,
       expected = pe$expected, weighted = ponderado)
}

chisq_txt <- function(t) {
  base <- paste0("χ²(", t$df, ") = ", fmt_num(t$statistic))
  if (isTRUE(t$weighted) && !is.null(t$f)) {
    gl <- function(x) if (abs(x - round(x)) < 0.005) fmt_int(round(x)) else fmt_num(x, 2)
    base <- paste0(base, " · Rao-Scott F(", gl(t$f$df[1]), "; ", gl(t$f$df[2]), ") = ", fmt_num(t$f$F))
  }
  base
}

# Orden de las categorías ------------------------------------------------------------
# Opción de vista de Explorar (no cambia los datos ni el historial): las categorías van en el
# orden de los datos o por frecuencia, de más a menos o de menos a más. Las variables ordinales
# conservan siempre su orden, que es el de la escala. Se guarda en la receta del resultado
# (spec$orden), de modo que los informes lo mantienen.

orden_choices <- c("Como están en los datos" = "original", "De más a menos frecuente" = "desc",
                   "De menos a más frecuente" = "asc")

# Categorías que no son una respuesta como las demás (no sabe, no contesta, otros…): con la
# casilla «dejar al final» activa van detrás de las demás, sean cuales sean sus frecuencias.
# Se reconocen por el nombre, sin mirar mayúsculas, tildes ni signos (NS/NC, N.S./N.C., Ns-Nr…).
es_residual <- function(x) {
  s <- chartr("áéíóúüñ", "aeiouun", tolower(trimws(as.character(x))))
  solo <- gsub("[^a-z]", "", s)
  solo %in% c("ns", "nc", "nr", "nsnc", "nsnr", "nosabe", "nocontesta", "noresponde", "nosabenocontesta", "nosabenoresponde",
              "noconsta", "noprocede", "noaplica", "noaplicable", "noopina", "sinrespuesta", "sindatos", "sindato",
              "otro", "otra", "otros", "otras", "resto") |
    grepl("^no (sabe|contesta|responde|consta|procede|aplica|opina)", s) |
    grepl("^otr[oa]s?([^a-z]|$)", s)                      # «Otros (especificar)», «Otros partidos»
}

# Posiciones que ordenan `n` según `orden`; con empates se mantiene el orden de partida. Si se
# dan `nombres` y `finales`, las categorías residuales (NS/NC, Otros…) pasan al final.
orden_pos <- function(n, orden, nombres = NULL, finales = FALSE) {
  pos <- switch(orden %||% "original", desc = order(-n, seq_along(n)), asc = order(n, seq_along(n)), seq_along(n))
  if (isTRUE(finales) && !is.null(nombres) && length(pos) > 1) {
    res <- es_residual(nombres)[pos]
    pos <- c(pos[!res], pos[res])
  }
  pos
}

# Reordena las categorías de las variables categóricas de `vars` según su frecuencia (ponderada
# si hay pesos), contando los casos que tienen dato en todas las variables del análisis para que
# el orden coincida con el de los totales de la tabla. Con `finales`, las categorías como NS/NC
# u Otros quedan al final. Las ordinales solo se reordenan con `ordinales` (su orden es el de la
# escala); siguen siendo ordinales, pero con las categorías en el orden pedido.
reordenar_categorias <- function(d, vars, weight = NULL, orden = "original", finales = TRUE, ordinales = FALSE) {
  if (!orden %in% c("desc", "asc")) return(d)
  vars <- unique(vars[vars %in% names(d)])
  fs <- vars[vapply(d[vars], function(x) is.factor(x) && (isTRUE(ordinales) || !is.ordered(x)), logical(1))]
  if (!length(fs)) return(d)
  w <- weights_of(d, weight)
  ok <- stats::complete.cases(d[vars])
  for (v in fs) {
    x <- d[[v]]
    n <- vapply(levels(x), function(l) sum(w[ok & !is.na(x) & x == l]), numeric(1))
    lv <- levels(x)[orden_pos(n, orden, levels(x), finales)]
    new <- factor(as.character(x), levels = lv, ordered = is.ordered(x))
    for (a in c("label", "codes", "orden_color")) if (!is.null(attr(x, a, exact = TRUE))) attr(new, a) <- attr(x, a, exact = TRUE)
    d[[v]] <- new
  }
  d
}

# Las opciones (columnas 0/1) de un conjunto de respuesta múltiple, ordenadas por cuántos casos las marcan.
mr_reordenar <- function(m, w, orden, finales = TRUE, extras = attr(m, "extras")) {
  if (!orden %in% c("desc", "asc") || ncol(m) < 2) return(m)
  n <- colSums(as.matrix(m) * w, na.rm = TRUE)
  m[, orden_pos(n, orden, mr_nombres_orden(colnames(m), extras), finales), drop = FALSE]
}

# Una variable ----------------------------------------------------------------------

explore_one <-function(d, v, weight = NULL, chart = NULL, ic = FALSE) {
  need_var(d, v)
  x <- d[[v]]
  w <- weights_of(d, weight)
  lab <- var_label(d, v)
  wtxt <- if (!is.null(weight) && nzchar(weight)) t_(" · ponderado") else ""
  if (is.factor(x)) {
    lv <- levels(x)
    n <- vapply(lv, function(l) sum(w[!is.na(x) & x == l]), numeric(1))
    nas <- sum(w[is.na(x)])
    tot <- sum(n) + nas
    tab <- data.frame(Categoría = lv, n = round(n, 1), `%` = fmt_pct(n / tot),
                      `% válido` = fmt_pct(n / sum(n)), check.names = FALSE)
    if (nas > 0) tab <- rbind(tab, data.frame(Categoría = "Perdidos", n = round(nas, 1), `%` = fmt_pct(nas / tot),
                                              `% válido` = "", check.names = FALSE))
    tab <- rbind(tab, data.frame(Categoría = "Total", n = round(tot, 1), `%` = "100,0%",
                                 `% válido` = "", check.names = FALSE))
    pd <- data.frame(cat = factor(lv, levels = lv), pct = n / sum(n), n = n)
    pd$cat <- con_orden_color(pd$cat, x)
    ch <- pick_chart(chart, "cat")
    ic <- ic && ch %in% graficos_con_ic("cat")
    if (ic) pd <- con_intervalos(pd, sum(n), sum(w[!is.na(x)]^2))      # la base de todos: los casos válidos
    p <- plot_cat(pd, ch)
    list(pd = pd, chart = ch, ic = ic, title = lab,
         subtitle = paste0(t_("Frecuencias · n = "), fmt_int(round(sum(n))), wtxt, ic_subtitulo(ic)),
         table = tab, stats = paste0(t_("Categoría más frecuente: "), lv[which.max(n)], " (", fmt_pct(max(n) / sum(n)), ")."),
         plot = p)
  } else if (is.numeric(x)) {
    ok <- !is.na(x)
    m <- sum(w[ok] * x[ok]) / sum(w[ok])
    qs <- wq(x, w, c(0.25, 0.5, 0.75))
    tab <- data.frame(
      Estadístico = c("Casos válidos", "Perdidos", "Media", "Mediana", "Desviación típica",
                      "Mínimo", "Percentil 25", "Percentil 75", "Máximo"),
      Valor = c(fmt_int(sum(ok)), fmt_int(sum(!ok)), fmt_num(m), fmt_num(qs[2]), fmt_num(wsd(x, w)),
                fmt_num(min(x, na.rm = TRUE)), fmt_num(qs[1]), fmt_num(qs[3]), fmt_num(max(x, na.rm = TRUE))))
    pd <- data.frame(x = x[ok], w = w[ok])
    p <- plot_num(pd, pick_chart(chart, "num"), m, lab)
    list(pd = pd, chart = pick_chart(chart, "num"), m = m, qs = qs,
         title = lab, subtitle = paste0(t_("Distribución · n = "), fmt_int(sum(ok)), wtxt),
         table = tab, stats = paste0(t_("Media "), fmt_num(m), t_("; la mitad de los casos está entre "),
                                     fmt_num(qs[1]), t_(" y "), fmt_num(qs[3]), "."),
         plot = p)
  } else {
    tb <- sort(table(x), decreasing = TRUE)
    tab <- data.frame(Valor = names(tb), n = as.integer(tb), check.names = FALSE)
    tab <- utils::head(tab, 30)
    list(title = lab, subtitle = paste0(t_("Variable de texto · "), fmt_int(length(tb)), t_(" valores distintos")),
         table = tab, stats = t_("Las variables de texto no tienen gráfico. Si son categorías, cambia su tipo a categórica en el paso Datos."),
         plot = NULL)
  }
}

# Varias variables a la vez («supertabla») -------------------------------------------------
# Una sola tabla que encadena las tablas de una variable de cada una. Cada variable abre con una fila
# propia con su nombre (ocupa todo el ancho) y sigue con las columnas comunes:
#   Categoría | n | % / Media | % válido / Desv. típica
# Categórica (ordinal incluida): una fila por categoría (n, % sobre el total, % válido). Numérica: una
# fila con los casos válidos, la media (en la columna del %) y la desviación típica (en la del % válido).
# Conjunto de respuesta múltiple: una fila por opción (casos que la marcan, % de todos los casos y % de los
# que responden). Opcionales: la fila de «Perdidos» y la de «Total» (todos los casos de la variable).
# Con ponderación, todos los n son casos ponderados. Las variables de texto se saltan y se avisa.
# La tabla lleva en attr(, "cabeceras") qué filas son de encabezado, para combinarlas en pantalla y en los
# informes. Para el CSV, `plana` repite la variable en cada fila (Variable | Categoría | n | % | % válido).

super_cols <- c("Variable", "Categoría", "n", "% / Media", "% válido / Desv. típica")

explore_super <- function(d, vars, weight = NULL, orden = "original", finales = TRUE, ordinales = FALSE,
                          perdidos = TRUE, totales = FALSE, listwise = FALSE) {
  vars <- unique(vars[!is.na(vars) & nzchar(vars)])
  es_mr <- startsWith(vars, "mr:")
  for (v in vars[!es_mr]) need_var(d, v)
  for (v in vars[es_mr]) mr_find(d, v)
  w0 <- weights_of(d, weight)
  wtxt <- if (!is.null(weight) && nzchar(weight)) t_(" · ponderado") else ""
  tipo_de <- function(v) if (startsWith(v, "mr:")) "mr" else if (is.factor(d[[v]])) "cat" else if (is.numeric(d[[v]])) "num" else "txt"
  tipos <- vapply(vars, tipo_de, "")
  saltadas <- vapply(vars[tipos == "txt"], function(v) var_label(d, v), "")
  vars <- vars[tipos != "txt"]; tipos <- tipos[tipos != "txt"]
  if (!length(vars)) stop(t_("Ninguna de las variables elegidas es categórica, numérica ni de respuesta múltiple: no hay nada que resumir."))
  # Con listwise solo cuentan los casos con dato en TODAS las variables: los demás pasan a pesar 0, de modo
  # que todos los n coinciden y no queda ningún perdido (no se quitan filas para no perder etiquetas ni conjuntos).
  w <- w0
  if (isTRUE(listwise)) {
    valido <- Reduce(`&`, lapply(vars, function(v) {
      if (startsWith(v, "mr:")) mr_validos(mr_incidences(d, mr_find(d, v))) else !is.na(d[[v]])
    }))
    w <- ifelse(valido, w0, 0)
    if (!any(w > 0)) stop(t_("Ningún caso tiene datos en todas las variables elegidas."))
  }
  # un data.frame numérico por variable: Variable, Categoría, n, c4, c5, tipo (formato de c4 y c5) y rol de la fila
  filas <- list()
  fila <- function(lab, cat, n, c4, c5, tipo, rol = "dato") data.frame(Variable = lab, Categoría = cat, n = n, c4 = c4, c5 = c5,
                                                                       tipo = tipo, rol = rol, stringsAsFactors = FALSE)
  for (i in seq_along(vars)) {
    v <- vars[i]
    if (tipos[i] == "cat") {
      lab <- var_label(d, v)
      # cada variable se ordena por sus propias frecuencias (no hay casos comunes entre ellas)
      dd <- d[v]; dd$.peso <- w
      x <- reordenar_categorias(dd, v, ".peso", orden, finales, ordinales)[[v]]
      lv <- levels(x)
      n <- vapply(lv, function(l) sum(w[!is.na(x) & x == l]), numeric(1))
      nas <- sum(w[is.na(x)])
      tot <- sum(n) + nas
      f <- fila(lab, lv, unname(n), unname(n) / tot, unname(n) / sum(n), "pct")
    } else if (tipos[i] == "num") {
      lab <- var_label(d, v)
      x <- d[[v]]
      ok <- !is.na(x)
      nas <- sum(w[!ok]); n <- sum(w[ok]); tot <- n + nas
      f <- fila(lab, t_("Media y desv. típica"), n, if (n > 0) sum(w[ok] * x[ok]) / n else NA_real_, wsd(x, w), "num")
    } else {
      s <- mr_find(d, v)
      lab <- mr_label(s)
      m <- mr_freq(d, s, w)
      casos <- attr(m, "casos"); nas <- attr(m, "sin_respuesta"); tot <- casos + nas
      nombres <- mr_nombres_orden(m$opcion, attr(m, "extras"))
      if (orden %in% c("desc", "asc") && nrow(m) > 1) m <- m[orden_pos(m$n, orden, nombres, finales), , drop = FALSE]
      # % sobre todos los casos y % sobre los que responden (el equivalente a «% válido»); suman más de 100%
      f <- fila(lab, m$opcion, m$n, m$n / tot, m$pct_casos, "pct")
    }
    if (nas > 0 && !isFALSE(perdidos)) f <- rbind(f, fila(lab, t_("Perdidos"), nas, nas / tot, NA_real_, "pct", "perdidos"))
    if (isTRUE(totales)) f <- rbind(f, fila(lab, "Total", tot, 1, NA_real_, "pct", "total"))
    filas[[length(filas) + 1]] <- rbind(fila(lab, NA_character_, NA_real_, NA_real_, NA_real_, "cab", "cab"), f)
  }
  raw <- do.call(rbind, filas)
  rownames(raw) <- NULL
  es_cab <- raw$rol == "cab"; es_pct <- raw$tipo == "pct"
  c4 <- ifelse(es_pct, fmt_pct(raw$c4), fmt_num(raw$c4))
  c5 <- ifelse(es_pct, ifelse(is.na(raw$c5), "", fmt_pct(raw$c5)), fmt_num(raw$c5))
  # lo que se ve: el nombre de cada variable en su propia fila (se combina a todo el ancho) y las demás filas debajo
  tabla <- data.frame(ifelse(es_cab, raw$Variable, raw$Categoría), ifelse(es_cab, "", fmt_int(raw$n)),
                      ifelse(es_cab, "", c4), ifelse(es_cab, "", c5), stringsAsFactors = FALSE, check.names = FALSE)
  names(tabla) <- super_cols[-1]
  attr(tabla, "cabeceras") <- which(es_cab)
  attr(tabla, "bloques") <- unname(vars)      # la variable de cada bloque: en un informe se eligen por su nombre
  # el CSV: una fila por categoría con la variable repetida, sin las filas de encabezado
  plana <- data.frame(raw$Variable, raw$Categoría, fmt_int(raw$n), c4, c5, stringsAsFactors = FALSE, check.names = FALSE)[!es_cab, ]
  names(plana) <- super_cols
  rownames(plana) <- NULL
  cuenta <- function(t, sing, plur) { k <- sum(tipos == t); if (k) paste(k, if (k == 1) sing else plur) }
  partes <- c(cuenta("cat", t_("categórica"), t_("categóricas")), cuenta("num", t_("numérica"), t_("numéricas")),
              cuenta("mr", t_("de respuesta múltiple"), t_("de respuesta múltiple")))
  partes <- if (length(partes) > 1) paste0(paste(utils::head(partes, -1), collapse = ", "), t_(" y "), utils::tail(partes, 1)) else partes
  casos_txt <- if (isTRUE(listwise)) {
    paste0(fmt_int(sum(w)), t_(" casos con datos en todas las variables ("), fmt_int(sum(w0) - sum(w)), t_(" excluidos)"))
  } else paste0(fmt_int(sum(w)), t_(" casos"))
  stats <- paste0(t_("En las categóricas: casos (n), % sobre todos los casos y % sin contar los perdidos. "),
                  t_("En las numéricas: casos válidos (n), media y desviación típica. "),
                  if (any(tipos == "mr")) t_("En los conjuntos de respuesta múltiple: casos que marcan cada opción, su % sobre todos los casos y su % sobre los que responden (suman más de 100%). "),
                  paste0(vapply(vars[tipos == "mr"], function(v) {
                    s <- mr_find(d, v)
                    nota <- mr_nota(s)
                    if (nzchar(nota)) paste0(t_("En «"), mr_label(s), "»:", nota, " ") else ""
                  }, ""), collapse = ""),
                  if (isTRUE(totales)) t_("El total de cada variable cuenta todos sus casos, también los perdidos aunque su fila no se muestre. "),
                  if (nzchar(wtxt)) t_("Con ponderación, n son casos ponderados. "),
                  if (isTRUE(listwise)) t_("Solo se han usado los casos con datos en todas las variables, así que n es el mismo en todas y no hay perdidos. "),
                  if (length(saltadas)) paste0(t_("No se han incluido por ser de texto: "), paste(saltadas, collapse = ", "), "."))
  list(title = paste0(t_("Resumen de "), length(filas), if (length(filas) == 1) t_(" variable") else t_(" variables")),
       subtitle = paste0(partes, " · ", casos_txt, wtxt),
       table = tabla, plana = plana, raw = raw, cabeceras = which(es_cab), kind = "super", saltadas = unname(saltadas),
       stats = trimws(stats), plot = NULL)
}

# Excel de una supertabla: como se ve (el nombre de cada variable en una fila combinada), pero con números de
# verdad y su formato de porcentaje o de decimales.
export_super_xlsx <- function(r, file, pal = NULL) {
  raw <- r$raw
  es_cab <- raw$rol == "cab"
  df <- data.frame(ifelse(es_cab, raw$Variable, raw$Categoría), raw$n, raw$c4, raw$c5, check.names = FALSE, stringsAsFactors = FALSE)
  names(df) <- super_cols[-1]
  df <- tabla_traducida(df)
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "Tabla")
  openxlsx::writeData(wb, "Tabla", r$title, startRow = 1)
  openxlsx::addStyle(wb, "Tabla", openxlsx::createStyle(textDecoration = "bold", fontSize = 13), rows = 1, cols = 1)
  openxlsx::writeData(wb, "Tabla", r$subtitle, startRow = 2)
  openxlsx::addStyle(wb, "Tabla", openxlsx::createStyle(fontColour = "#555555", fontSize = 10), rows = 2, cols = 1)
  tc <- table_colors(pal)
  openxlsx::writeData(wb, "Tabla", df, startRow = 4, headerStyle = openxlsx::createStyle(
    textDecoration = "bold", fgFill = tc$head, fontColour = tc$head_text, border = "bottom", wrapText = TRUE))
  fila <- function(i) i + 4
  sty <- function(fmt) openxlsx::createStyle(numFmt = fmt)
  openxlsx::addStyle(wb, "Tabla", sty("#,##0"), rows = fila(which(!es_cab)), cols = 2, gridExpand = TRUE)
  p <- which(raw$tipo == "pct"); nm <- which(raw$tipo == "num")
  if (length(p)) openxlsx::addStyle(wb, "Tabla", sty("0.0%"), rows = fila(p), cols = 3:4, gridExpand = TRUE)
  if (length(nm)) openxlsx::addStyle(wb, "Tabla", sty("0.00"), rows = fila(nm), cols = 3:4, gridExpand = TRUE)
  cab <- which(es_cab)
  for (i in cab) openxlsx::mergeCells(wb, "Tabla", cols = 1:4, rows = fila(i))
  openxlsx::addStyle(wb, "Tabla", openxlsx::createStyle(textDecoration = "bold", fgFill = tc$low, border = "top"),
                     rows = fila(cab), cols = 1:4, gridExpand = TRUE, stack = TRUE)
  tot <- which(raw$rol == "total")
  if (length(tot)) openxlsx::addStyle(wb, "Tabla", openxlsx::createStyle(textDecoration = "bold", border = "top"),
                                      rows = fila(tot), cols = 1:4, gridExpand = TRUE, stack = TRUE)
  if (nzchar(r$stats %||% "")) openxlsx::writeData(wb, "Tabla", r$stats, startRow = nrow(df) + 6)
  openxlsx::setColWidths(wb, "Tabla", 1:4, c(42, 12, 14, 22))
  openxlsx::freezePane(wb, "Tabla", firstActiveRow = 5)
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
}

# Dos variables -------------------------------------------------------------------------

explore_two <- function(d, v1, v2, weight = NULL, pct = "col", chart = NULL, counts = FALSE, asteriscos = "resto",
                        simbolos = NULL, ic = FALSE) {
  need_var(d, v1); need_var(d, v2)
  x <- d[[v1]]; y <- d[[v2]]
  if (is.factor(x) && is.factor(y)) return(explore_catcat(d, v1, v2, weight, pct, chart, counts, asteriscos, simbolos, ic))
  if (is.numeric(x) && is.factor(y)) return(explore_numcat(d, v1, v2, weight, chart, asteriscos, simbolos))
  if (is.factor(x) && is.numeric(y)) return(explore_numcat(d, v2, v1, weight, chart, asteriscos, simbolos))
  if (is.numeric(x) && is.numeric(y)) return(explore_numnum(d, v1, v2, weight, chart))
  stop(t_("No se puede cruzar una variable de texto. Cambia su tipo en el paso Datos."))
}

# Tabla cruzada: v1 en filas, v2 en columnas.
#   pct = "col": porcentajes verticales (cada columna suma 100%)
#   pct = "row": porcentajes horizontales (cada fila suma 100%)
#   pct = "total": sobre el total de casos
explore_catcat <- function(d, v1, v2, weight, pct, chart, counts = FALSE, asteriscos = "resto", simbolos = NULL,
                           ic = FALSE) {
  w <- weights_of(d, weight)
  ok <- !is.na(d[[v1]]) & !is.na(d[[v2]])
  sin_na <- function(f) factor(as.character(f), levels = levels(f)[!is.na(levels(f))], ordered = is.ordered(f))
  dd <- data.frame(a = droplevels(sin_na(d[[v1]][ok])), b = droplevels(sin_na(d[[v2]][ok])), w = w[ok])
  dd <- dd[!is.na(dd$a) & !is.na(dd$b), , drop = FALSE]
  ct <- stats::xtabs(w ~ a + b, data = dd)
  n <- sum(ct)
  prop <- switch(pct,
    col = sweep(ct, 2, colSums(ct), "/"),
    row = sweep(ct, 1, rowSums(ct), "/"),
    ct / n)
  cell <- function(pr, n) if (counts) paste0(fmt_pct(pr), " (", fmt_int(round(n)), ")") else fmt_pct(pr)
  m <- matrix(cell(prop, ct), nrow = nrow(ct), dimnames = dimnames(ct))
  rs <- rowSums(ct); cs <- colSums(ct)
  if (pct == "col") {
    m <- cbind(m, Total = cell(rs / n, rs))
    m <- rbind(m, Total = cell(rep(1, ncol(m)), c(cs, n)))          # cada columna suma 100%
    if (!counts) m <- rbind(m, n = fmt_int(round(c(cs, n))))
  } else if (pct == "row") {
    m <- cbind(m, Total = cell(rep(1, nrow(ct)), rs))                          # cada fila suma 100%
    m <- rbind(m, Total = c(cell(cs / n, cs), cell(1, n)))
    if (!counts) m <- cbind(m, n = fmt_int(round(c(rs, n))))
  } else {
    m <- cbind(m, Total = cell(rs / n, rs))
    m <- rbind(m, Total = c(cell(cs / n, cs), cell(1, n)))
  }
  tab <- cbind(stats::setNames(data.frame(rownames(m), check.names = FALSE), var_label(d, v1)),
               as.data.frame(m, check.names = FALSE, stringsAsFactors = FALSE))
  rownames(tab) <- NULL
  attr(tab, "cifras") <- TRUE
  if (!identical(asteriscos, "no") && n > 0) {            # casillas que difieren, como en las tablas amplias
    pond <- !is.null(weight) && nzchar(weight)
    cr <- cruces_calcular(dd, "a", "b", weight = if (pond) "w")$filas$a$cruces$b
    est <- switch(pct, col = "pct_col", row = "pct_row", "pct_tot")
    tab <- marcar_tabla(tab, cruces_marcas_casillas(cr, est, asteriscos, rs, n, pond), seq_len(nrow(ct)), 1L + seq_len(ncol(ct)),
                        est, asteriscos, simbolos)
  }
  test <- chisq_w(dd$a, dd$b, if (!is.null(weight) && nzchar(weight)) dd$w)
  cv <- test$v
  stats_txt <- paste0(chisq_txt(test), " · ", p_txt(test$p),
                      t_(" · V de Cramér = "), fmt_num(cv), t_(". Asociación "), strength(cv), t_(" y "), signif_text(test$p), ".")
  if (isTRUE(test$weighted)) stats_txt <- paste(stats_txt, t_("Con datos ponderados, la p sale de la corrección de Rao-Scott."))
  if (any(test$expected < 5)) stats_txt <- paste(stats_txt, t_("Atención: hay casillas con menos de 5 casos esperados."))
  stats_txt <- paste(c(stats_txt, leyenda_marcas(tab)), collapse = " ")

  pd <- as.data.frame(as.table(prop))
  names(pd) <- c("a", "b", "pct")
  if (ic) {                                                   # la base de cada %: su columna, su fila o el total
    base <- function(m) switch(pct, col = matrix(colSums(m), nrow(m), ncol(m), byrow = TRUE),
                               row = matrix(rowSums(m), nrow(m), ncol(m)), matrix(sum(m), nrow(m), ncol(m)))
    pd <- con_intervalos(pd, base(ct), base(stats::xtabs(w^2 ~ a + b, data = dd)))
  }
  # El gráfico muestra la variable 1 dentro de cada categoría de la variable 2 (o al revés con % por fila).
  if (pct == "row") {
    pd$grupo <- pd$a; pd$serie <- pd$b; xl <- var_label(d, v1); fl <- var_label(d, v2)
  } else {
    pd$grupo <- pd$b; pd$serie <- pd$a; xl <- var_label(d, v2); fl <- var_label(d, v1)
  }
  pd$serie <- con_orden_color(pd$serie, d[[if (pct == "row") v2 else v1]])      # el color va con la categoría, no con su sitio
  ic <- ic && pick_chart(chart, "catcat") %in% graficos_con_ic("catcat")
  p <- plot_catcat(pd, ct, pick_chart(chart, "catcat"), pct, xl, fl)
  # `chart`: el gráfico interactivo lo necesita para poner los % dentro de las barras apiladas
  list(chart = pick_chart(chart, "catcat"), ic = ic, test = test, pd = pd, xl = xl, fl = fl,
       title = paste(var_label(d, v1), t_("según"), tolower(var_label(d, v2))),
       subtitle = paste0(var_label(d, v1), t_(" en filas · "), var_label(d, v2), t_(" en columnas · "),
                         switch(pct, col = t_("% verticales (por columna)"), row = t_("% horizontales (por fila)"), t_("% sobre el total")),
                         " · n = ", fmt_int(round(n)), if (!is.null(weight) && nzchar(weight)) t_(" · ponderado") else "",
                         ic_subtitulo(ic)),
       table = tab, stats = stats_txt, plot = p)
}

explore_numcat <- function(d, vn, vc, weight, chart = NULL, asteriscos = "resto", simbolos = NULL) {
  w <- weights_of(d, weight)
  ok <- !is.na(d[[vn]]) & !is.na(d[[vc]])
  x <- d[[vn]][ok]; g <- droplevels(d[[vc]][ok]); ww <- w[ok]
  tab <- do.call(rbind, lapply(levels(g), function(l) {
    s <- g == l
    data.frame(Grupo = l, n = fmt_int(sum(s)),
               Media = fmt_num(sum(ww[s] * x[s]) / sum(ww[s])),
               Mediana = fmt_num(wq(x[s], ww[s], 0.5)),
               `Desv. típica` = fmt_num(wsd(x[s], ww[s])), check.names = FALSE)
  }))
  names(tab)[1] <- var_label(d, vc)
  attr(tab, "cifras") <- TRUE
  if (!identical(asteriscos, "no") && nlevels(g) > 1) {    # la media de cada grupo frente al resto o al total (prueba t)
    pond <- !is.null(weight) && nzchar(weight)
    b <- cruces_calcular(data.frame(x = x, g = g, w = ww), "x", "g", weight = if (pond) "w")$filas$x
    est <- con_signo(cruces_t_medias(b$cruces$g, b$total, pond, asteriscos))
    est <- est[match(levels(g), names(est))]
    est[is.na(est)] <- 0
    tab <- marcar_tabla(tab, est, seq_len(nlevels(g)), 3L, "pct_col", asteriscos, simbolos,
                        texto = if (identical(asteriscos, "total")) t_("del total") else t_("del resto de los grupos"))
  }
  fit <- tryCatch(stats::lm(x ~ g, weights = ww), error = function(e) NULL)
  stats_txt <- t_("No se ha podido calcular la prueba.")
  a <- NULL
  if (!is.null(fit) && nlevels(g) > 1) {
    a <- stats::anova(fit)
    eta2 <- a[1, "Sum Sq"] / sum(a[, "Sum Sq"])
    stats_txt <- paste0(t_("ANOVA: F("), a[1, "Df"], ", ", a[2, "Df"], ") = ", fmt_num(a[1, "F value"]),
                        " · ", p_txt(a[1, "Pr(>F)"]), " · η² = ", fmt_num(eta2, 3),
                        t_(". Diferencia de medias "), signif_text(a[1, "Pr(>F)"]), ".")
  }
  stats_txt <- paste(c(stats_txt, leyenda_marcas(tab)), collapse = " ")
  pd <- data.frame(x = x, g = con_orden_color(g, d[[vc]]), w = ww)
  ch <- pick_chart(chart, "numcat")
  p <- plot_numcat(pd, ch, var_label(d, vc), var_label(d, vn))
  list(anova = a, pd = pd, sin_leyenda = ch != "densidades", title = paste(var_label(d, vn), t_("según"), tolower(var_label(d, vc))),
       subtitle = paste0(t_("Comparación de grupos · n = "), fmt_int(length(x))),
       table = tab, stats = stats_txt, plot = p)
}

explore_numnum <- function(d, v1, v2, weight, chart = NULL) {
  ok <- !is.na(d[[v1]]) & !is.na(d[[v2]])
  x <- d[[v1]][ok]; y <- d[[v2]][ok]
  pe <- suppressWarnings(stats::cor.test(x, y, method = "pearson"))
  sp <- suppressWarnings(stats::cor.test(x, y, method = "spearman", exact = FALSE))
  tab <- data.frame(
    Medida = c("Correlación de Pearson (r)", "Correlación de Spearman (ρ)", "Casos"),
    Valor = c(fmt_num(unname(pe$estimate), 3), fmt_num(unname(sp$estimate), 3), fmt_int(length(x))),
    p = c(fmt_p(pe$p.value), fmt_p(sp$p.value), ""))
  r <- unname(pe$estimate)
  stats_txt <- paste0(t_("Relación "), strength(r), if (r >= 0) t_(" y positiva") else t_(" y negativa"),
                      ", ", signif_text(pe$p.value), ".")
  p <- plot_numnum(data.frame(x = x, y = y), pick_chart(chart, "numnum"), var_label(d, v1), var_label(d, v2))
  list(title = paste0(var_label(d, v1), t_(" y "), tolower(var_label(d, v2))),
       subtitle = paste0(t_("Relación entre dos variables numéricas · n = "), fmt_int(length(x))),
       table = tab, stats = stats_txt, plot = p)
}

# Al cruzar dos (variables o conjuntos) hace falta algún caso con dato en las dos: sin ninguno
# no hay tabla, y al intentar construirla saltaba un error de R que no se entiende.
comprobar_cruce <- function(d, v1, v2) {
  lado <- function(v) {
    if (startsWith(v, "mr:")) {
      s <- mr_find(d, v)
      return(list(nombre = mr_label(s), con_dato = mr_validos(mr_incidences(d, s))))
    }
    need_var(d, v)
    list(nombre = var_label(d, v), con_dato = !is.na(d[[v]]))
  }
  a <- lado(v1); b <- lado(v2)
  for (x in list(a, b)) if (!any(x$con_dato)) stop(t_("«%s» no tiene ningún dato.", x$nombre))
  if (!any(a$con_dato & b$con_dato)) stop(t_("Ningún caso tiene dato a la vez en «%s» y en «%s».", a$nombre, b$nombre))
}

# Vuelve a calcular un resultado de Explorar a partir de su receta (la que se guarda
# con cada resultado): modo, variables, ponderación y opciones.
explore_from_spec <- function(d, spec, cubo = NULL) {
  if (!is.null(spec$nombres)) {                 # cómo se nombran las variables; los resultados guardados antes no lo tienen
    old <- options(caring.nombres = spec$nombres)
    on.exit(options(old), add = TRUE)
  }
  v1 <- spec$v1; v2 <- spec$v2; w <- spec$weight
  orden <- spec$orden %||% "original"           # los resultados guardados antes no lo tienen
  fin <- !isFALSE(spec$finales)                 # NS/NC, Otros… al final: activado salvo que se desmarque
  ord <- isTRUE(spec$ordinales)                 # las ordinales solo se reordenan si se pide
  d <- anotar_colores(d, c(v1, v2, spec$v3))    # cada categoría conserva su color aunque cambie de sitio
  ast <- spec$asteriscos %||% "resto"           # casillas que difieren: con qué se comparan, o «no»
  if (identical(spec$mode, "three")) return(explore_tres(d, spec, cubo))     # tabla amplia con variable de control
  if (identical(spec$mode, "two") && (length(spec$filas) > 1 || length(spec$columnas) > 1)) {
    # varias variables en filas y/o columnas: tabla amplia (sin gráfico)
    return(explore_cruces(d, spec$filas, spec$columnas, weight = w, estadistico = spec$estadistico %||% "pct_col",
                          cols = spec$cols, ponderado = !isFALSE(spec$ponderado), orden = orden, finales = fin,
                          ordinales = ord, cubo = cubo, mostrar = spec$mostrar,
                          asteriscos = spec$asteriscos %||% "resto", simbolos = spec$simbolos))
  }
  if (identical(spec$mode, "two")) {
    if (identical(v1, v2)) stop(t_("Elige dos variables distintas."))
    comprobar_cruce(d, v1, v2)
    if (startsWith(v1, "mr:") || startsWith(v2, "mr:")) {
      if (startsWith(v1, "mr:") && startsWith(v2, "mr:")) {
        return(explore_mr_mr(d, v1, v2, weight = w, chart = spec$chart, counts = isTRUE(spec$counts), orden = orden, finales = fin,
                             asteriscos = ast, simbolos = spec$simbolos, ic = isTRUE(spec$ic)))
      }
      set <- if (startsWith(v1, "mr:")) v1 else v2
      otra <- if (startsWith(v1, "mr:")) v2 else v1
      need_var(d, otra)
      if (is.numeric(d[[otra]])) return(explore_mr_num(d, set, otra, weight = w, chart = spec$chart, orden = orden, finales = fin,
                                                       asteriscos = ast, simbolos = spec$simbolos))
      d <- reordenar_categorias(d, otra, w, orden, fin, ord)
      return(explore_mr_cat(d, set, otra, weight = w, chart = spec$chart, counts = isTRUE(spec$counts), orden = orden, finales = fin,
                            asteriscos = ast, simbolos = spec$simbolos, ic = isTRUE(spec$ic)))
    }
    d <- reordenar_categorias(d, c(v1, v2), w, orden, fin, ord)
    return(explore_two(d, v1, v2, weight = w, pct = spec$pct %||% "col", chart = spec$chart, counts = isTRUE(spec$counts),
                       asteriscos = ast, simbolos = spec$simbolos, ic = isTRUE(spec$ic)))
  }
  if (length(spec$vars) > 1) {
    return(explore_super(d, spec$vars, weight = w, orden = orden, finales = fin, ordinales = ord,
                         perdidos = !isFALSE(spec$perdidos %||% spec$perdidos_num), totales = isTRUE(spec$totales),
                         listwise = isTRUE(spec$listwise)))
  }
  if (startsWith(v1, "mr:")) explore_mr(d, v1, weight = w, chart = spec$chart, orden = orden, finales = fin, ic = isTRUE(spec$ic))
  else explore_one(reordenar_categorias(d, v1, w, orden, fin, ord), v1, weight = w, chart = spec$chart, ic = isTRUE(spec$ic))
}

# Exporta un resultado de Explorar como imagen.
save_plot_png <- function(p, file, width = 9, height = 5) {
  ggplot2::ggsave(file, p, width = width, height = height, dpi = 150, bg = "white")
  file
}

# Imagen de una tabla (para vista previa en el editor de informes).
save_table_png <- function(tab, title, file) {
  .caring$png_error <- NULL
  ft <- flextable_caring(tab)
  tryCatch(quiet_ft(flextable::save_as_image(ft, path = file)), error = function(e) {
    message("No se pudo crear la imagen de la tabla: ", conditionMessage(e))     # queda en el registro del servidor
    png_registrar_error(e)
    NULL
  })
}

# flextable (0.9.x) llama a una función de gdtools que ya está obsoleta y avisa en la
# consola («'m_str_extents' is deprecated»). No afecta al resultado: se silencia.
quiet_ft <- function(expr) {
  withCallingHandlers(expr, warning = function(w) {
    if (inherits(w, "deprecatedWarning") || grepl("m_str_extents|strings_sizes", conditionMessage(w))) {
      invokeRestart("muffleWarning")
    }
  })
}

# Colores de una tabla según la paleta (cabecera del color principal; texto blanco u oscuro
# según el contraste). Sin paleta: los de siempre.
table_colors <- function(pal = NULL) {
  P <- chart_palettes[[if (!is.null(pal) && pal %in% names(chart_palettes)) pal else "netcoin"]]
  head <- P$main
  rgb <- grDevices::col2rgb(head)[, 1] / 255
  list(head = head, head_text = if (sum(c(0.299, 0.587, 0.114) * rgb) > 0.6) "#1A1A1A" else "#FFFFFF", low = P$low)
}

flextable_caring <- function(tab, pal = NULL) quiet_ft({
  tc <- table_colors(pal)
  # las tablas de cifras (cruces), con los números a la derecha, como en pantalla
  derecha <- isTRUE(attr(tab, "cifras", exact = TRUE)) || !is.null(attr(tab, "cab_superior", exact = TRUE)) ||
    !is.null(attr(tab, "sig_celdas", exact = TRUE))
  tab <- tabla_traducida(tab)
  entera <- tab
  tab <- tabla_desdoblada(tab)                               # las marcas, en su propia columna
  marcas_cols <- which(attr(tab, "col_marcas", exact = TRUE) %||% logical())
  sup <- attr(tab, "cab_superior", exact = TRUE)
  orig <- names(tab)
  if (anyDuplicated(orig)) names(tab) <- paste0("c", seq_along(tab))       # flextable no admite nombres repetidos («Sí» en dos variables)
  ft <- flextable::flextable(tab)
  if (anyDuplicated(orig)) ft <- flextable::set_header_labels(ft, values = stats::setNames(as.list(orig), names(tab)))
  ctl <- attr(tab, "cab_control", exact = TRUE)
  if (!is.null(sup) && nrow(sup)) {
    # cabecera de dos filas (tabla amplia de cruces): la variable de columna sobre sus categorías; los Total y la
    # primera columna repiten su nombre arriba para combinarse hacia abajo. Con variable de control, una tercera fila
    # encima con sus categorías
    arriba <- c(orig[1], ifelse(nzchar(sup$texto), sup$texto, orig[sup$desde]))
    ft <- flextable::add_header_row(ft, values = arriba, colwidths = c(1L, sup$hasta - sup$desde + 1L), top = TRUE)
    if (!is.null(ctl)) {
      ft <- flextable::add_header_row(ft, values = c(orig[1], ctl$texto), colwidths = c(1L, ctl$hasta - ctl$desde + 1L), top = TRUE)
    }
    ft <- flextable::merge_v(ft, j = c(1, sup$desde[!nzchar(sup$texto)]), part = "header")
    ft <- flextable::align(ft, align = "center", part = "header")
    ft <- flextable::align(ft, j = 1, align = "left", part = "header")
  }
  if (derecha && ncol(tab) > 1) {
    ft <- flextable::align(ft, j = seq_len(ncol(tab))[-1], align = "right", part = "body")
    if (is.null(sup)) ft <- flextable::align(ft, j = seq_len(ncol(tab))[-1], align = "right", part = "header")
  }
  if (length(marcas_cols)) {                                  # el título abarca el número y sus marcas, que van sin hueco
    fila <- flextable::nrow_part(ft, "header")
    for (k in marcas_cols) ft <- flextable::merge_at(ft, i = fila, j = c(k - 1L, k), part = "header")
    ft <- flextable::align(ft, i = fila, j = marcas_cols - 1L, align = "center", part = "header")
    ft <- flextable::align(ft, j = marcas_cols, align = "left", part = "body")
    ft <- flextable::padding(ft, j = marcas_cols - 1L, padding.right = 0, part = "body")
    ft <- flextable::padding(ft, j = marcas_cols, padding.left = 0, part = "body")
  }
  ft <- flextable::font(ft, fontname = "Arial", part = "all")
  ft <- flextable::fontsize(ft, size = 10, part = "all")
  ft <- flextable::bold(ft, part = "header")
  ft <- flextable::color(ft, color = tc$head_text, part = "header")
  ft <- flextable::bg(ft, bg = tc$head, part = "header")
  ft <- flextable::border_remove(ft)
  ft <- flextable::hline(ft, border = officer::fp_border(color = "#E3E3E3"), part = "body")
  # una raya entre los bloques de la variable de control
  if (!is.null(ctl)) ft <- flextable::vline(ft, j = ctl$desde - 1L, border = officer::fp_border(color = "#9E9E9E", width = 1.5), part = "all")
  # filas que encabezan un bloque (cada variable de la tabla conjunta): el texto se combina a todo el ancho
  cab <- attr(tab, "cabeceras", exact = TRUE)
  cab <- cab[cab %in% seq_len(nrow(tab))]
  if (length(cab) && ncol(tab) > 1) {
    for (i in cab) ft <- flextable::merge_at(ft, i = i, j = seq_len(ncol(tab)), part = "body")
    ft <- flextable::bold(ft, i = cab, part = "body")
    ft <- flextable::bg(ft, i = cab, bg = tc$low, part = "body")
    ft <- flextable::border(ft, i = cab, border.top = officer::fp_border(color = "#C6C6C6", width = 1.5), part = "body")
  }
  # casillas que difieren de la referencia (cruces múltiples): asteriscos en color, o en cursiva si no los lleva
  sig <- attr(tab, "sig_celdas", exact = TRUE)
  if (!is.null(sig) && isTRUE(attr(tab, "sig_ast", exact = TRUE))) {
    letra <- function(...) officer::fp_text_lite(...)   # sin tamaño ni tipo: los de la celda, aunque luego se reduzcan
    for (i in which(rowSums(sig != 0) > 0)) for (j in which(sig[i, ] != 0)) {
      v <- as.character(tab[i, j])
      ft <- flextable::compose(ft, i = i, j = j, part = "body", value = flextable::as_paragraph(
        flextable::as_chunk(sub("[*]+$", "", v), props = letra()),
        flextable::as_chunk(strrep("*", abs(sig[i, j])),
                            props = letra(bold = TRUE, color = cruces_colores[[if (sig[i, j] > 0) "arriba" else "abajo"]]))))
    }
  } else if (!is.null(sig)) {
    for (i in which(rowSums(sig != 0) > 0)) ft <- flextable::italic(ft, i = i, j = which(sig[i, ] != 0), part = "body")
  }
  # y las de interacción del bloque «Todos»: cruces en su color, o en cursiva
  inter <- attr(tab, "inter_celdas", exact = TRUE)
  if (!is.null(inter)) for (i in which(rowSums(inter != 0) > 0)) for (j in which(inter[i, ] != 0)) {
    ft <- if (isTRUE(attr(tab, "sig_ast", exact = TRUE))) {
      flextable::compose(ft, i = i, j = j, part = "body", value = flextable::as_paragraph(
        flextable::as_chunk(sub("†+$", "", as.character(tab[i, j])), props = officer::fp_text_lite()),
        flextable::as_chunk(strrep("†", inter[i, j]), props = officer::fp_text_lite(bold = TRUE, color = cruces_color_inter))))
    } else flextable::italic(ft, i = i, j = j, part = "body")
  }
  ft <- flextable::autofit(ft)
  if (length(marcas_cols)) {      # autofit no cuenta los títulos combinados: cada pareja ocupa lo que su columna sin partir
    w <- anchos_partidos(entera, texto_columnas(entera) + 17.2, 10, 5) / 72      # márgenes y la holgura de autofit
    ft <- flextable::width(ft, j = seq_along(w), width = w)
  }
  ft
})

# Respuesta múltiple ----------------------------------------------------------------------

mr_find <- function(d, id) {
  name <- sub("^mr:", "", id)
  s <- mrsets(d)[[name]]
  if (is.null(s)) stop(t_("No existe el conjunto de respuesta múltiple «%s».", name))
  s
}

# Frecuencias de un conjunto: % de casos (suma más de 100%) y % de respuestas.
explore_mr <- function(d, id, weight = NULL, chart = NULL, orden = "original", finales = TRUE, ic = FALSE) {
  s <- mr_find(d, id)
  w <- weights_of(d, weight)
  f <- mr_freq(d, s, w)
  opciones0 <- f$opcion                                       # orden original de las opciones: fija su color
  casos <- attr(f, "casos"); resp <- attr(f, "respuestas"); sin_respuesta <- attr(f, "sin_respuesta")
  if (orden %in% c("desc", "asc") && nrow(f) > 1) {
    nombres <- mr_nombres_orden(f$opcion, attr(f, "extras"))
    f <- f[orden_pos(f$n, orden, nombres, finales), , drop = FALSE]; rownames(f) <- NULL
  }
  # con la base por pregunta, los % de casos de las opciones no se pueden sumar
  por_opcion <- identical(s$base, "opcion")
  tab <- data.frame(Opción = f$opcion, n = fmt_int(round(f$n)), `% de casos` = fmt_pct(f$pct_casos),
                    `% de respuestas` = ifelse(is.na(f$pct_resp), "–", fmt_pct(f$pct_resp)), check.names = FALSE)
  tab <- rbind(tab, data.frame(Opción = "Total", n = fmt_int(round(resp)), `% de casos` = if (por_opcion) "–" else fmt_pct(resp / casos),
                               `% de respuestas` = "100,0%", check.names = FALSE))
  pd <- data.frame(cat = factor(f$opcion, levels = f$opcion), pct = f$pct_casos, n = f$n)
  attr(pd$cat, "orden_color") <- opciones0
  ch <- pick_chart(chart, "mr")
  ic <- ic && ch %in% graficos_con_ic("mr")
  if (ic) {                                                   # cada opción tiene su base
    m <- mr_incidences(d, s)
    ok <- mr_validos(m)
    E <- !is.na(as.matrix(m)[ok, f$opcion, drop = FALSE])
    pd <- con_intervalos(pd, colSums(E * w[ok]), colSums(E * w[ok]^2))
  }
  p <- plot_cat(pd, ch) + ggplot2::labs(x = if (ch == "barras_v") NULL else t_("% de casos"),
                                        y = if (ch == "barras_v") t_("% de casos") else NULL)
  list(pd = pd, chart = ch, ic = ic, title = mr_label(s),
       subtitle = paste0(t_("Respuesta múltiple · "), fmt_int(round(casos)), t_(" casos con respuesta"),
                         if (!is.null(weight) && nzchar(weight)) t_(" · ponderado") else "", ic_subtitulo(ic)),
       table = tab, plot = p,
       stats = paste0(t_("Cada caso marca de media "), fmt_num(resp / casos), t_(" opciones. El % de casos suma más de 100% "),
                      t_("porque se puede marcar más de una opción"),
                      if (sin_respuesta > 0) paste0("; ", fmt_int(round(sin_respuesta)), t_(" casos no responden al conjunto")) else "",
                      ".", mr_nota(s)))
}

# Conjunto (en filas) según una variable categórica (en columnas): % de casos de cada grupo.
explore_mr_cat <- function(d, id, vc, weight = NULL, chart = NULL, counts = FALSE, orden = "original", finales = TRUE,
                           asteriscos = "resto", simbolos = NULL, ic = FALSE) {
  s <- mr_find(d, id)
  need_var(d, vc)
  if (!is.factor(d[[vc]])) stop(t_("Un conjunto de respuesta múltiple solo se puede cruzar con una variable categórica."))
  w <- weights_of(d, weight)
  m <- mr_incidences(d, s)
  extras <- attr(m, "extras")
  ok <- mr_validos(m) & !is.na(d[[vc]])
  m <- m[ok, , drop = FALSE]; g <- droplevels(d[[vc]][ok]); ww <- w[ok]
  opciones0 <- names(m)                                       # orden original de las opciones: fija su color
  m <- mr_reordenar(m, ww, orden, finales, extras)
  X <- as.matrix(m); E <- !is.na(X); X[!E] <- 0               # E: quién cuenta en la base de cada opción
  casos_g <- tapply(ww, g, sum)
  por_grupo <- function(M, peso = ww) {
    r <- sapply(levels(g), function(l) colSums(M[g == l, , drop = FALSE] * peso[g == l]))
    if (is.null(dim(r))) r <- matrix(r, nrow = ncol(M), dimnames = list(colnames(M), levels(g)))
    r
  }
  n_og <- por_grupo(X)
  pct <- n_og / por_grupo(E * 1)
  tot <- colSums(X * ww) / colSums(E * ww)
  cell <- function(pr, n) if (counts) paste0(fmt_pct(pr), " (", fmt_int(round(n)), ")") else fmt_pct(pr)
  tabm <- matrix(cell(pct, n_og), nrow = nrow(pct), dimnames = list(rownames(pct), colnames(pct)))
  tabm <- cbind(tabm, Total = cell(tot, colSums(X * ww)))
  tabm <- rbind(tabm, `Casos (n)` = fmt_int(round(c(casos_g, sum(ww)))))
  tab <- cbind(stats::setNames(data.frame(rownames(tabm), check.names = FALSE), mr_label(s)),
               as.data.frame(tabm, check.names = FALSE, stringsAsFactors = FALSE))
  rownames(tab) <- NULL
  attr(tab, "cifras") <- TRUE
  if (!identical(asteriscos, "no")) {       # casillas que difieren: el % de cada grupo, con la misma prueba que la tabla amplia
    pond <- !is.null(weight) && nzchar(weight)
    b <- cruces_calcular(d, paste0("mr:", s$name), vc, weight = if (pond) weight)$filas[[1]]
    sfx <- if (pond) "_w" else "_sp"
    est <- cruces_marcas_casillas(b$cruces[[1]], "pct_col", asteriscos, b[[paste0("total", sfx)]],
                                  b[[paste0("elig", sfx)]] %||% b[[paste0("base", sfx)]], pond)
    est <- est[match(rownames(pct), rownames(est)), match(levels(g), colnames(est)), drop = FALSE]
    est[is.na(est)] <- 0
    tab <- marcar_tabla(tab, est, seq_len(nrow(pct)), 1L + seq_len(nlevels(g)), "pct_col", asteriscos, simbolos,
                        texto = if (identical(asteriscos, "total")) t_("del total") else t_("del resto de los grupos"))
  }
  pd <- as.data.frame(as.table(pct)); names(pd) <- c("serie", "grupo", "pct")
  pd$serie <- factor(pd$serie, levels = rownames(pct))
  attr(pd$serie, "orden_color") <- opciones0
  ch <- pick_chart(chart, "mrcat")
  ic <- ic && ch %in% graficos_con_ic("mrcat")
  if (ic) pd <- con_intervalos(pd, por_grupo(E * 1), por_grupo(E * 1, ww^2))
  p <- plot_catcat(pd, NULL, ch, "col", var_label(d, vc), mr_label(s)) +
    ggplot2::labs(y = paste(t_("% de casos dentro de"), tolower(var_label(d, vc))))
  leyenda <- leyenda_marcas(tab)
  list(title = paste(mr_label(s), t_("según"), tolower(var_label(d, vc))),
       subtitle = paste0(mr_label(s), t_(" en filas · "), var_label(d, vc), t_(" en columnas · % de casos de cada grupo · n = "),
                         fmt_int(round(sum(ww))), if (!is.null(weight) && nzchar(weight)) t_(" · ponderado") else "",
                         ic_subtitulo(ic)),
       table = tab, plot = p, pd = pd, chart = ch, ic = ic,
       stats = paste0(t_("Cada columna suma más de 100% porque se puede marcar más de una opción."), mr_nota(s),
                      if (!is.null(leyenda)) paste0(" ", leyenda)))
}

# Conjunto (en filas) según una variable numérica: para cada opción, el resumen de la variable
# numérica entre los casos que la marcan. Un caso cuenta en todas las opciones que marca.
explore_mr_num <- function(d, id, vn, weight = NULL, chart = NULL, orden = "original", finales = TRUE,
                           asteriscos = "resto", simbolos = NULL) {
  s <- mr_find(d, id)
  need_var(d, vn)
  if (!is.numeric(d[[vn]])) stop(t_("Un conjunto de respuesta múltiple solo se puede cruzar con una variable categórica o numérica."))
  w <- weights_of(d, weight)
  m <- mr_incidences(d, s)
  extras <- attr(m, "extras")
  ok <- mr_validos(m) & !is.na(d[[vn]])
  m <- m[ok, , drop = FALSE]; x <- d[[vn]][ok]; ww <- w[ok]
  opciones0 <- names(m)                                       # orden original de las opciones: fija su color
  m <- mr_reordenar(m, ww, orden, finales, extras)
  opts <- names(m)
  res <- lapply(seq_along(opts), function(j) {
    si <- !is.na(m[[j]]) & m[[j]] == 1; no <- !is.na(m[[j]]) & m[[j]] == 0
    list(n = sum(si), media = if (any(si)) sum(ww[si] * x[si]) / sum(ww[si]) else NA_real_,
         mediana = wq(x[si], ww[si], 0.5), sd = wsd(x[si], ww[si]),
         media_no = if (any(no)) sum(ww[no] * x[no]) / sum(ww[no]) else NA_real_)
  })
  g <- function(k) vapply(res, function(r) as.numeric(r[[k]]), numeric(1))
  cols <- c(mr_label(s), "n", "Media", "Mediana", "Desv. típica", "Media de quienes no la marcan")
  tab <- data.frame(opts, fmt_int(g("n")), fmt_num(g("media")), fmt_num(g("mediana")), fmt_num(g("sd")),
                    fmt_num(g("media_no")), stringsAsFactors = FALSE)
  names(tab) <- cols
  tot <- data.frame("Total", fmt_int(length(x)), fmt_num(sum(ww * x) / sum(ww)), fmt_num(wq(x, ww, 0.5)),
                    fmt_num(wsd(x, ww)), "", stringsAsFactors = FALSE)
  names(tot) <- cols
  tab <- rbind(tab, tot)
  attr(tab, "cifras") <- TRUE
  if (!identical(asteriscos, "no")) {       # la media de quienes marcan cada opción, con la misma prueba que la tabla amplia
    pond <- !is.null(weight) && nzchar(weight)
    b <- cruces_calcular(d, vn, paste0("mr:", s$name), weight = if (pond) weight)$filas[[1]]
    est <- con_signo(cruces_t_medias(b$cruces[[1]], b$total, pond, asteriscos))
    est <- est[match(opts, names(est))]
    est[is.na(est)] <- 0
    tab <- marcar_tabla(tab, est, seq_along(opts), 3L, "pct_col", asteriscos, simbolos,
                        texto = if (identical(asteriscos, "total")) t_("del total") else t_("de la media de quienes no la marcan"))
  }
  con_casos <- which(g("n") > 0)
  pd <- do.call(rbind, lapply(con_casos, function(j) { si <- which(m[[j]] == 1)
    data.frame(x = x[si], g = opts[j], w = ww[si], stringsAsFactors = FALSE) }))
  pd$g <- factor(pd$g, levels = opts[con_casos])
  attr(pd$g, "orden_color") <- opciones0
  ch <- pick_chart(chart, "mrnum")
  p <- plot_numcat(pd, ch, mr_label(s), var_label(d, vn))
  p <- p + ggplot2::labs(caption = paste(c(p$labels$caption, t_("Cada caso cuenta en todas las opciones que marca")), collapse = " · "))
  leyenda <- leyenda_marcas(tab)
  list(kind = "mrnum", sin_leyenda = ch != "densidades", title = paste(var_label(d, vn), t_("según"), tolower(mr_label(s))),
       subtitle = paste0(var_label(d, vn), t_(" entre quienes marcan cada opción de "), mr_label(s), " · n = ", fmt_int(length(x)),
                         if (!is.null(weight) && nzchar(weight)) t_(" · ponderado") else ""),
       table = tab, plot = p,
       stats = paste0(t_("Un mismo caso puede estar en varias filas porque se puede marcar más de una opción."), mr_nota(s),
                      if (!is.null(leyenda)) paste0(" ", leyenda)))
}

# Dos conjuntos: entre los casos que marcan cada opción del primero (filas), el % que marca cada
# opción del segundo (columnas).
explore_mr_mr <- function(d, id1, id2, weight = NULL, chart = NULL, counts = FALSE, orden = "original", finales = TRUE,
                          asteriscos = "resto", simbolos = NULL, ic = FALSE) {
  s1 <- mr_find(d, id1); s2 <- mr_find(d, id2)
  if (identical(s1$name, s2$name)) stop(t_("Elige dos conjuntos distintos."))
  w <- weights_of(d, weight)
  m1 <- mr_incidences(d, s1); m2 <- mr_incidences(d, s2)
  ok <- mr_validos(m1) & mr_validos(m2)
  A <- as.matrix(m1[ok, , drop = FALSE]); B <- as.matrix(m2[ok, , drop = FALSE]); ww <- w[ok]
  opciones0 <- colnames(A)                                    # orden original de las opciones: fija su color
  A <- mr_reordenar(A, ww, orden, finales, attr(m1, "extras")); B <- mr_reordenar(B, ww, orden, finales, attr(m2, "extras"))
  EB <- (!is.na(B)) * 1                                       # quién cuenta en la base de cada columna
  A[is.na(A)] <- 0; B[is.na(B)] <- 0
  n_ij <- t(A * ww) %*% B
  n_i <- colSums(A * ww); n_j <- colSums(B * ww); N <- sum(ww)
  pct <- n_ij / (t(A * ww) %*% EB); pct[!is.finite(pct)] <- 0
  cell <- function(pr, n) if (counts) paste0(fmt_pct(pr), " (", fmt_int(round(n)), ")") else fmt_pct(pr)
  tm <- matrix(cell(pct, n_ij), nrow = nrow(pct), dimnames = list(colnames(A), colnames(B)))
  tm <- cbind(tm, `Casos (n)` = fmt_int(round(n_i)))
  tm <- rbind(tm, Total = c(cell(n_j / colSums(EB * ww), n_j), fmt_int(round(N))))
  tab <- cbind(stats::setNames(data.frame(rownames(tm), check.names = FALSE), mr_label(s1)),
               as.data.frame(tm, check.names = FALSE, stringsAsFactors = FALSE))
  rownames(tab) <- NULL
  attr(tab, "cifras") <- TRUE
  if (!identical(asteriscos, "no")) {                     # casillas que difieren, como en las tablas amplias (% de fila)
    cr <- cruces_calcular(d, paste0("mr:", s1$name), paste0("mr:", s2$name), weight = weight)$filas[[1]]$cruces[[1]]
    est <- cruces_marcas_casillas(cr, "pct_row", asteriscos, NULL, NULL, !is.null(weight) && nzchar(weight))
    est <- est[match(colnames(A), rownames(est)), match(colnames(B), colnames(est)), drop = FALSE]
    tab <- marcar_tabla(tab, est, seq_len(ncol(A)), 1L + seq_len(ncol(B)), "pct_row", asteriscos, simbolos)
  }
  pd <- as.data.frame(as.table(pct)); names(pd) <- c("serie", "grupo", "pct")
  pd$serie <- factor(pd$serie, levels = colnames(A)); pd$grupo <- factor(pd$grupo, levels = colnames(B))
  attr(pd$serie, "orden_color") <- opciones0
  ch <- pick_chart(chart, "mrmr")
  ic <- ic && ch %in% graficos_con_ic("mrmr")
  if (ic) pd <- con_intervalos(pd, t(A * ww) %*% EB, t(A * ww^2) %*% EB)
  ylab <- paste(t_("% de quienes marcan cada opción de"), tolower(mr_label(s1)))
  p <- plot_catcat(pd, NULL, ch, "row", mr_label(s2), mr_label(s1), ylab = ylab) + ggplot2::labs(y = ylab)
  leyenda <- leyenda_marcas(tab)
  list(kind = "mrmr", chart = ch, ic = ic, pd = pd, title = paste0(mr_label(s1), t_(" y "), tolower(mr_label(s2))),
       subtitle = paste0(mr_label(s1), t_(" en filas · "), mr_label(s2), t_(" en columnas · % de casos de cada fila · n = "), fmt_int(round(N)),
                         if (!is.null(weight) && nzchar(weight)) t_(" · ponderado") else "", ic_subtitulo(ic)),
       table = tab, plot = p,
       stats = paste0(t_("Entre los casos que marcan cada opción de «"), mr_label(s1), t_("» (fila), el % que marca cada opción de «"), mr_label(s2),
                      t_("» (columna). Las filas suman más de 100% porque se puede marcar más de una opción. "),
                      t_("Solo cuentan los "), fmt_int(round(sum(ok))), t_(" casos que responden a los dos conjuntos."),
                      paste0(vapply(list(s1, s2), function(s) if (nzchar(mr_nota(s))) paste0(t_(" En «"), mr_label(s), "»:", mr_nota(s)) else "", ""),
                             collapse = ""),
                      if (!is.null(leyenda)) paste0(" ", leyenda)))
}

# Tres variables: la relación entre dos variables dentro de cada categoría de una
# tercera (variable de control). Una tabla y una prueba por cada grupo de control.
explore_three <- function(d, v1, v2, v3, weight = NULL, pct = "col", chart = NULL, counts = FALSE, ic = FALSE) {
  if (any(startsWith(c(v1, v2, v3), "mr:"))) stop(t_("Los conjuntos de respuesta múltiple no se pueden usar con tres dimensiones: elige solo variables."))
  for (v in c(v1, v2, v3)) need_var(d, v)
  if (anyDuplicated(c(v1, v2, v3))) stop(t_("Elige tres variables distintas."))
  if (!is.factor(d[[v3]])) stop(t_("La variable de control tiene que ser categórica. Si es numérica, agrúpala en tramos en el paso Datos."))
  k <- chart_kind(d, v1, v2)
  if (!k %in% c("catcat", "numcat")) {
    stop(t_("Con variable de control se pueden cruzar dos categóricas, o una numérica y una categórica."))
  }
  ctrl <- droplevels(d[[v3]])
  capas <- levels(ctrl)
  if (length(capas) > 12) stop(t_("La variable de control tiene demasiadas categorías (%s). Agrúpalas antes en el paso Datos.", length(capas)))
  kind3 <- paste0(k, "3")
  ch <- pick_chart(chart, kind3)
  lab3 <- var_label(d, v3)
  partes <- list(); tabs <- list(); pds <- list(); lineas <- character(); sig <- 0; validas <- 0
  for (L in capas) {
    sub <- subset_rows(d, !is.na(ctrl) & ctrl == L)
    r <- tryCatch(if (k == "catcat") explore_catcat(sub, v1, v2, weight, pct, NULL, counts, "no", ic = ic)
                  else if (is.numeric(d[[v1]])) explore_numcat(sub, v1, v2, weight, asteriscos = "no")
                  else explore_numcat(sub, v2, v1, weight, asteriscos = "no"),
                  error = function(e) NULL)
    if (is.null(r)) { lineas <- c(lineas, paste0(L, t_(": sin casos suficientes"))); next }
    tb <- r$table
    tb <- cbind(stats::setNames(data.frame(c(L, rep("", nrow(tb) - 1)), check.names = FALSE), lab3), tb)
    tabs[[L]] <- tb
    pd <- r$pd; pd$capa <- L; pds[[L]] <- pd
    if (k == "catcat") {
      t <- r$test
      if (!is.na(t$p)) { validas <- validas + 1; if (t$p < 0.05) sig <- sig + 1 }
      lineas <- c(lineas, paste0(L, ": ", chisq_txt(t), " · ", p_txt(t$p), " · V = ", fmt_num(t$v)))
    } else if (!is.null(r$anova)) {
      a <- r$anova; pv <- a[1, "Pr(>F)"]
      validas <- validas + 1; if (isTRUE(pv < 0.05)) sig <- sig + 1
      lineas <- c(lineas, paste0(L, ": F(", a[1, "Df"], ", ", a[2, "Df"], ") = ", fmt_num(a[1, "F value"]), " · ", p_txt(pv)))
    }
  }
  if (!length(tabs)) stop(t_("Ningún grupo de la variable de control tiene casos suficientes."))
  tab <- rbind_fill_chr(tabs)
  pd <- do.call(rbind, pds)
  pd$capa <- factor(pd$capa, levels = capas)
  # al juntar las capas se pierde el orden original de los colores: se recupera de las variables
  if (k == "catcat") pd$serie <- con_orden_color(pd$serie, d[[if (pct == "row") v2 else v1]])
  else pd$g <- con_orden_color(pd$g, d[[if (is.numeric(d[[v1]])) v2 else v1]])
  # cuatro paneles van en 2 × 2: en 3 + 1, ggplotly los coloca mal (dos quedan vacíos y los otros, superpuestos)
  faceta <- ggplot2::facet_wrap(ggplot2::vars(.data$capa), labeller = ggplot2::label_wrap_gen(28),
                                ncol = if (length(pds) == 4) 2 else min(3, length(pds)))
  p <- if (k == "catcat") {
    plot_catcat(pd, NULL, ch, pct, if (pct == "row") var_label(d, v1) else var_label(d, v2),
                if (pct == "row") var_label(d, v2) else var_label(d, v1)) + faceta
  } else {
    vn <- if (is.numeric(d[[v1]])) v1 else v2; vc <- setdiff(c(v1, v2), vn)
    plot_numcat(pd, ch, var_label(d, vc), var_label(d, vn)) + faceta
  }
  p <- p + ggplot2::theme(strip.text = ggplot2::element_text(face = "bold", size = 11, hjust = 0),
                          strip.background = ggplot2::element_rect(fill = "#EEF4FE", colour = NA),
                          # con varias filas de paneles, sitio para que el rótulo de una no pise la de arriba (interactivo)
                          panel.spacing.y = grid::unit(22, "pt"))
  prueba <- if (k == "catcat") "χ²" else "ANOVA"
  ic <- ic && ch %in% graficos_con_ic(kind3)
  list(title = paste0(var_label(d, v1), t_(" según "), tolower(var_label(d, v2)), t_(", por "), tolower(lab3)),
       subtitle = paste0(t_("Control: "), lab3, " · ", length(tabs), t_(" grupos"),
                         if (k == "catcat") paste0(" · ", switch(pct, col = t_("% verticales"), row = t_("% horizontales"), t_("% sobre el total de cada grupo"))),
                         if (!is.null(weight) && nzchar(weight)) t_(" · ponderado") else "", ic_subtitulo(ic)),
       table = tab, plot = p, pd = pd, kind = kind3, ic = ic,
       chart =if (k == "catcat") ch,          # no en numéricas: «caja» y «violin» son los de una sola variable
       sin_leyenda = k == "numcat" && ch != "densidades",       # el eje ya nombra los grupos
       stats = paste0(t_("La relación es significativa (p < 0,05) en "), sig, t_(" de "), validas, t_(" grupos de "), tolower(lab3),
                      " (", prueba, t_(" en cada grupo). "), paste(lineas, collapse = " | "), "."))
}

# Une tablas de texto con columnas distintas (las que faltan quedan con «—»).
rbind_fill_chr <- function(tabs) {
  cols <- unique(unlist(lapply(tabs, names)))
  out <- do.call(rbind, unname(lapply(tabs, function(t) {
    for (c in setdiff(cols, names(t))) t[[c]] <- "—"
    t[cols]
  })))
  rownames(out) <- NULL
  out
}
