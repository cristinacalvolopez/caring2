# Gráficos interactivos ------------------------------------------------------------------------
# Versión interactiva (plotly) de los gráficos de Explorar, con la misma estética que las
# redes de netCoin: fuente Roboto, fondo blanco, paleta d3 y textos en español.

plotly_caring <- function(w, filename = "grafico") {
  w <- suppressWarnings(plotly::plotly_build(w))
  w$x$layout <- set_font_family(w$x$layout)
  w$x$data <- lapply(w$x$data, set_font_family)
  w <- plotly::layout(w,
    font = list(family = caring_font, size = 13, color = "#333333"),
    paper_bgcolor = "#FFFFFF", plot_bgcolor = "#FFFFFF",
    hoverlabel = list(bgcolor = "#FFFFFF", bordercolor = pal_main(),
                      font = list(family = caring_font, size = 13, color = "#1A1A1A")),
    margin = list(t = 40, r = 20, b = 60, l = 60))
  # ejes con texto algo más pequeño para que no se monten las categorías
  for (k in grep("^[xy]axis[0-9]*$", names(w$x$layout), value = TRUE)) {
    w$x$layout[[k]]$tickfont <- utils::modifyList(w$x$layout[[k]]$tickfont %||% list(), list(size = 11, family = caring_font))
  }
  plotly::config(w, locale = "es", displaylogo = FALSE, responsive = TRUE,
    modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d", "toggleSpikelines",
                               "hoverCompareCartesian", "hoverClosestCartesian"),
    toImageButtonOptions = list(format = "png", filename = filename, scale = 2))
}

# r: resultado de explore_*(). Devuelve un htmlwidget o NULL si no hay gráfico.
to_plotly <- function(r) {
  if (is.null(r$plot)) return(NULL)
  if (isTRUE(r$chart %in% c("sectores", "anillo")) && !is.null(r$pd)) {
    pd <- r$pd
    w <- plotly::plot_ly(pd, labels = ~cat, values = ~pct, type = "pie", sort = FALSE, direction = "clockwise",
                         hole = if (r$chart == "anillo") 0.5 else 0,
                         marker = list(colors = unname(pal_serie(pd$cat)), line = list(color = "#FFFFFF", width = 2)),
                         text = fmt_pct(pd$pct / sum(pd$pct), 0), customdata = fmt_pct(pd$pct / sum(pd$pct)),
                         textinfo = "text", texttemplate = "%{text}",
                         hovertemplate = "%{label}<br><b>%{customdata}</b><extra></extra>")
    return(plotly_caring(w))
  }
  # Barras de una variable: se dibujan directamente en plotly (ggplotly gira las horizontales)
  if (isTRUE(r$chart %in% c("barras_h", "barras_v")) && !is.null(r$pd)) {
    pd <- r$pd
    h <- r$chart == "barras_h"
    hover <- paste0(pd$cat, "<br><b>", fmt_pct(pd$pct), "</b>", if (!is.null(pd$n)) paste0(" · n = ", fmt_int(round(pd$n))) else "")
    con_ic <- isTRUE(r$ic) && !is.null(pd$lo)
    if (con_ic) hover <- paste0(hover, ic_texto(pd))
    tope <- if (con_ic) ic_tope(pd) else pd$pct                 # hasta dónde llega cada barra (con su intervalo)
    marcas <- pretty(c(0, max(tope, na.rm = TRUE)))
    # el rótulo, el del gráfico fijo: en un conjunto es «% de casos», no «% de respuestas válidas»
    eje_pct <- list(title = r$plot$labels[[if (h) "x" else "y"]], tickvals = marcas, ticktext = fmt_pct(marcas, 0),
                    range = c(0, max(tope, na.rm = TRUE) * if (con_ic) 1.18 else 1.12), zeroline = FALSE, gridcolor = "#E3E3E3")
    eje_cat <- list(title = "", categoryorder = "array", categoryarray = if (h) rev(levels(pd$cat)) else levels(pd$cat), automargin = TRUE)
    w <- plotly::plot_ly(pd, type = "bar", orientation = if (h) "h" else "v",
                         x = if (h) ~pct else ~cat, y = if (h) ~cat else ~pct,
                         marker = list(color = pal_main()), text = if (con_ic) NULL else fmt_pct(pd$pct),
                         textposition = if (con_ic) "none" else "outside",
                         cliponaxis = FALSE, textfont = list(size = 12, color = "#333333"),
                         hovertext = hover, hoverinfo = "text")
    w <- plotly::layout(w, xaxis = if (h) eje_pct else eje_cat, yaxis = if (h) eje_cat else eje_pct, bargap = 0.3)
    if (con_ic) w <- intervalos_en_barras(w, pd, h, tope)
    return(plotly_caring(w))
  }
  # Caja y violín de una variable: ggplotly no entiende que van en horizontal con el eje y vacío
  # (la caja sale como una línea y el violín queda con altura cero), así que se dibujan aquí.
  if (isTRUE(r$chart %in% c("caja", "violin")) && is.data.frame(r$pd) && all(c("x", "w") %in% names(r$pd))) {
    return(plotly_num_dist(r))
  }
  p <- r$plot
  tiene_hover <- any(vapply(p$layers, function(l) "text" %in% names(l$mapping), logical(1)))
  # Las etiquetas de valor (geom_text) no se colocan bien en plotly: el valor sale al pasar el ratón.
  # (salvo las que van encima de los intervalos, que ya están puestas por su posición)
  if (tiene_hover) p$layers <- Filter(function(l) !inherits(l$geom, "GeomText") || isTRUE(l$es_ic), p$layers)
  w <- suppressWarnings(suppressMessages(plotly::ggplotly(p, tooltip = if (tiene_hover) "text" else "all")))
  if (tiene_hover && isTRUE(r$ic)) w <- ajustar_cifras_ic(w)
  else if (tiene_hover) w <- bar_value_labels(w, apiladas = identical(r$chart, "apiladas"))
  else w <- clean_hover(w, p$labels$x, p$labels$y)
  # en caja, violín, medias y puntos por grupo, el eje ya nombra los grupos: la leyenda («(a,1)») sobra
  if (isTRUE(r$sin_leyenda)) w <- plotly::layout(suppressWarnings(plotly::plotly_build(w)), showlegend = FALSE)
  ajustar_paneles_leyenda(plotly_caring(w), paneles = inherits(p$facet, "FacetWrap"))
}

# Dos ajustes de lo que deja ggplotly:
#   - la leyenda de abajo: bajarla por debajo del título del eje (que va a una distancia fija) y poner su título encima
#     de las claves, para que con etiquetas largas no se corte;
#   - con paneles (variable de control) el título del eje vertical necesita más margen a la izquierda.
ajustar_paneles_leyenda <- function(w, paneles = FALSE) {
  w <- suppressWarnings(plotly::plotly_build(w))
  lg <- w$x$layout$legend
  if (identical(lg$orientation, "h") && isTRUE(lg$y < 0)) {
    w$x$layout$legend <- utils::modifyList(lg, list(y = -0.22, title = list(side = "top")))
  }
  if (paneles) w$x$layout$margin$l <- 80
  w
}

# Caja y bigotes o violín (horizontales) de una variable numérica. r: resultado de explore_one().
# La caja usa los percentiles ponderados de la tabla; el violín, como en el gráfico estático,
# no tiene en cuenta la ponderación.
plotly_num_dist <- function(r) {
  x <- r$pd$x; w <- r$pd$w
  q <- wq(x, w, c(0.25, 0.5, 0.75)); m <- r$m
  iqr <- q[3] - q[1]
  dentro <- x >= q[1] - 1.5 * iqr & x <= q[3] + 1.5 * iqr
  lo <- min(x[dentro]); hi <- max(x[dentro])
  fuera <- sort(unique(x[!dentro]))
  cat_y <- " "
  nota <- if (identical(r$chart, "violin") && length(unique(r$pd$w)) > 1)
    t_("El rombo es la media. La forma del violín no tiene en cuenta la ponderación.")
  else t_("El rombo es la media")
  eje_x <- list(title = paste0(r$title %||% "", "<br><sup>", nota, "</sup>"), zeroline = FALSE, gridcolor = "#E3E3E3")
  eje_y <- list(title = "", showticklabels = FALSE, showgrid = FALSE, zeroline = FALSE, fixedrange = TRUE)
  fig <- plotly::plot_ly()
  if (identical(r$chart, "violin")) {
    fig <- plotly::add_trace(fig, type = "violin", x = x, y = rep(cat_y, length(x)), orientation = "h",
      spanmode = "hard", points = FALSE, hoverinfo = "skip", showlegend = FALSE,
      fillcolor = pal_light(), line = list(color = pal_dark(), width = 1.5),
      box = list(visible = TRUE, width = 0.12, fillcolor = "#FFFFFF", line = list(color = "#333333", width = 1.5)),
      meanline = list(visible = FALSE))
  } else {
    fig <- plotly::add_trace(fig, type = "box", orientation = "h", y = cat_y,
      q1 = list(q[1]), median = list(q[2]), q3 = list(q[3]), lowerfence = list(lo), upperfence = list(hi),
      fillcolor = pal_light(), line = list(color = pal_dark(), width = 1.5), width = 0.5,
      hoverinfo = "skip", showlegend = FALSE)
    if (length(fuera)) {
      fig <- plotly::add_trace(fig, type = "scatter", mode = "markers", x = fuera, y = rep(cat_y, length(fuera)),
        marker = list(color = "#999999", size = 6), hoverinfo = "text", showlegend = FALSE,
        text = paste0(t_("Valor atípico: "), fmt_num(fuera)))
    }
  }
  # los valores se leen al pasar el ratón por los puntos clave; el rombo es la media
  claves <- c(lo, q, hi)
  fig <- plotly::add_trace(fig, type = "scatter", mode = "markers", x = claves, y = rep(cat_y, length(claves)),
    marker = list(color = "rgba(0,0,0,0)", size = 14), hoverinfo = "text", showlegend = FALSE,
    text = paste0(c(t_("Mínimo sin atípicos"), t_("Percentil 25"), t_("Mediana"), t_("Percentil 75"), t_("Máximo sin atípicos")),
                  ": ", fmt_num(claves)))
  fig <- plotly::add_trace(fig, type = "scatter", mode = "markers", x = m, y = cat_y,
    marker = list(symbol = "diamond", color = "#FFFFFF", size = 11, line = list(color = "#000000", width = 1.5)),
    hoverinfo = "text", showlegend = FALSE, text = paste0(t_("Media: "), fmt_num(m)))
  fig <- plotly::layout(fig, xaxis = eje_x, yaxis = eje_y, showlegend = FALSE)
  plotly::layout(plotly_caring(fig), margin = list(t = 30, r = 20, b = 90, l = 30))
}

# Textos de ayuda automáticos de ggplotly en español y sin variables internas.
clean_hover <- function(w, xlab = NULL, ylab = NULL) {
  w <- suppressWarnings(plotly::plotly_build(w))
  nombres <- c(count = t_("Casos"), density = t_("Densidad"), x = xlab %||% "x", y = ylab %||% "y", g = t_("Grupo"),
               fill = t_("Grupo"), colour = t_("Grupo"), level = t_("Nivel"), m = t_("Media"), lo = t_("IC inferior"), hi = t_("IC superior"),
               ymin = t_("Mínimo"), ymax = t_("Máximo"), lower = t_("Percentil 25"), upper = t_("Percentil 75"), middle = t_("Mediana"),
               ncount = t_("Proporción"), ndensity = t_("Densidad"), value = t_("Valor"))
  arregla <- function(t) {
    if (is.null(t) || !is.character(t)) return(t)
    vapply(t, function(s) {
      lineas <- strsplit(s, "<br />|<br>")[[1]]
      lineas <- lineas[!grepl("^\\s*(w|weight|group|PANEL|\\.data\\$w|text)\\s*:", lineas)]
      lineas <- vapply(lineas, function(l) {
        m <- regmatches(l, regexec("^\\s*([^:]+):\\s*(.*)$", l))[[1]]
        if (length(m) < 3) return(l)
        k <- trimws(m[2]); v <- trimws(m[3])
        k <- if (k %in% names(nombres)) nombres[[k]] else sub("^\\.data\\$", "", k)
        num <- suppressWarnings(as.numeric(v))
        if (!is.na(num) && is.finite(num)) v <- if (abs(num - round(num)) < 1e-9) fmt_int(num) else fmt_num(num, 2)
        paste0(k, ": ", v)
      }, "")
      paste(lineas, collapse = "<br>")
    }, "", USE.NAMES = FALSE)
  }
  w$x$data <- lapply(w$x$data, function(tr) { tr$text <- arregla(tr$text); tr$hovertext <- arregla(tr$hovertext); tr })
  w
}

# Intervalos sobre las barras de una variable dibujadas en plotly: los mismos trazos que en el gráfico fijo
# (segmentos_ic) como líneas sueltas, y la cifra de cada barra pasada la punta de su intervalo. En un eje de
# categorías, la posición numérica es el orden de la categoría contando desde 0.
intervalos_en_barras <- function(w, pd, h, tope) {
  pos <- if (h) nrow(pd) - as.integer(pd$cat) else as.integer(pd$cat) - 1
  s <- segmentos_ic(pd, pos, 0.1, pal_main())
  trazos <- lapply(seq_len(nrow(s)), function(i) {
    z <- s[i, ]
    list(type = "line", xref = "x", yref = "y", line = list(color = z$color, width = 1.8),
         x0 = if (h) z$de else z$a, x1 = if (h) z$hasta else z$b, y0 = if (h) z$a else z$de, y1 = if (h) z$b else z$hasta)
  })
  cifras <- lapply(seq_len(nrow(pd)), function(i) {
    a <- list(xref = "x", yref = "y", text = fmt_pct(pd$pct[i]), showarrow = FALSE, font = list(size = 12, color = "#333333"))
    c(a, if (h) list(x = tope[i], y = pos[i], xanchor = "left", xshift = 5)
         else list(x = pos[i], y = tope[i], yanchor = "bottom", yshift = 3))
  })
  plotly::layout(w, shapes = trazos, annotations = cifras)
}

# En las barras agrupadas con intervalos las cifras son texto suelto: se apoyan sobre la punta de su intervalo
# (ggplotly las centraría en ella) y no llevan recuadro de ayuda propio.
ajustar_cifras_ic <- function(w) {
  w <- suppressWarnings(plotly::plotly_build(w))
  w$x$data <- lapply(w$x$data, function(tr) {
    if (identical(tr$mode, "text")) {
      tr$hoverinfo <- "skip"
      tr$textposition <- "top center"
      tr$cliponaxis <- FALSE
    }
    tr
  })
  w
}

# Escribe el porcentaje en cada barra (dentro de plotly, para que quede en su sitio).
bar_value_labels <- function(w, apiladas = FALSE) {
  w <- suppressWarnings(plotly::plotly_build(w))
  w$x$data <- lapply(w$x$data, function(tr) {
    if (!identical(tr$type, "bar") || is.null(tr$text) || !any(grepl("%", tr$text))) return(tr)
    vals <- if (identical(tr$orientation, "h")) tr$x else tr$y
    if (!is.numeric(vals) || any(vals > 1.0001, na.rm = TRUE) || any(abs(as.numeric(tr$base %||% 0)) > 1.0001)) return(tr)
    tr$hovertext <- tr$text
    tr$hoverinfo <- "text"
    tr$text <- ifelse(vals >= 0.04 | !apiladas, fmt_pct(vals, 0), "")
    tr$textposition <- if (apiladas) "inside" else "outside"
    tr$insidetextanchor <- "middle"
    tr$cliponaxis <- FALSE
    tr$textfont <- list(family = caring_font, size = 12, color = if (apiladas) "#FFFFFF" else "#333333")
    tr
  })
  w
}

caring_font <- "Roboto, Helvetica, Arial, sans-serif"

# ggplotly copia la fuente de cada texto del gráfico («sans», que algunos navegadores
# muestran con serifa): se cambia en todos los elementos por la de caring2.
set_font_family <- function(x) {
  if (!is.list(x)) return(x)
  for (k in seq_along(x)) {
    nm <- names(x)[k]
    if (!is.null(nm) && identical(nm, "family")) x[[k]] <- caring_font
    else if (is.list(x[[k]])) x[[k]] <- set_font_family(x[[k]])
  }
  x
}

# Guarda el gráfico interactivo como un único archivo HTML (sin carpetas aparte).
save_plotly_html <- function(w, file, title = t_("Gráfico")) {
  tmp <- tempfile("pl-"); dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))
  w <- htmlwidgets::prependContent(w, htmltools::tags$style("body{margin:0;font-family:Roboto,Helvetica,Arial,sans-serif}"))
  suppressMessages(htmlwidgets::saveWidget(w, file.path(tmp, "index.html"), selfcontained = FALSE, libdir = "lib", title = title))
  writeLines(inline_html(tmp), file, useBytes = TRUE)
  invisible(file)
}

# Figura plotly (datos y diseño, sin la librería) para mostrar el gráfico interactivo en
# los informes dentro de caring2. Se guarda como texto JSON con el resultado (unos KB).
# En los informes la caja del gráfico es pequeña: una leyenda con textos muy largos la ocuparía entera y taparía el
# eje. Se hace al dibujar, así que vale también para los resultados ya guardados. Los textos se acortan en la leyenda
# y salen completos al pasar el ratón por las barras. Si no hay textos largos, la figura no se toca.
figura_compacta <- function(json, maximo = 45) {
  if (!is.character(json) || length(json) != 1 || !nzchar(json)) return(json)
  g <- tryCatch(jsonlite::fromJSON(json, simplifyVector = FALSE), error = function(e) NULL)
  nombres <- vapply(g$data, function(t) as.character(t$name %||% "")[1], "")
  if (!length(nombres) || max(nchar(nombres)) <= maximo || isFALSE(g$layout$showlegend)) return(json)
  partir <- function(x, ancho) paste(strwrap(x, ancho), collapse = "<br>")
  for (i in which(nchar(nombres) > maximo)) {
    t <- g$data[[i]]
    if (length(t$text)) t$hovertext <- lapply(unlist(t$text), function(v) paste0(partir(nombres[i], 60), "<br>", v))
    t$name <- acortar(nombres[i], maximo)
    g$data[[i]] <- t
  }
  g$layout$legend <- utils::modifyList(g$layout$legend %||% list(), list(y = -0.3, font = list(size = 11)))
  if (length(g$layout$legend$title)) g$layout$legend$title$side <- "top"
  for (eje in c("xaxis", "yaxis")) {
    titulo <- g$layout[[eje]]$title$text
    if (length(titulo) && nchar(titulo) > 22) {
      if (eje == "yaxis") g$layout[[eje]]$title$text <- partir(titulo, 22)
      g$layout[[eje]]$title$font$size <- 12
    }
  }
  as.character(jsonlite::toJSON(g, auto_unbox = TRUE, null = "null", digits = NA))
}

plotly_figure_json <- function(w) {
  b <- suppressWarnings(plotly::plotly_build(w))
  lay <- b$x$layout
  lay$width <- NULL; lay$height <- NULL
  lay$autosize <- TRUE
  lay$dragmode <- FALSE                     # en el editor, arrastrar mueve el elemento
  lay$margin <- list(t = 20, r = 16, b = 50, l = max(56, if (isTRUE(lay$margin$l > 60)) lay$margin$l else 0))
  as.character(plotly:::to_JSON(list(data = b$x$data, layout = lay)))
}

# Resultados al día con los datos ---------------------------------------------------------------
# Cada resultado guarda su receta (variables y opciones) y la «huella» de los cambios de
# datos con los que se hizo. Si los datos cambian (etiquetas, recodificaciones, filtros…),
# se rehace: tabla, textos, imagen, versión interactiva y, en las redes, la página HTML.
# Los informes y presentaciones apuntan a los resultados, así que se actualizan solos.
# Si un resultado ya no se puede rehacer (por ejemplo, se borró una variable), se deja como estaba.
recipe_hash <- function(recipe) digest::digest(recipe %||% list(), algo = "md5")

refresh_results <- function(dir, d, hash, progress = NULL, original = NULL, recipe = NULL) {
  actuales <- d
  rs <- list_results(dir)
  pend <- Filter(function(r) !identical(r$data_hash, hash), rs)
  n <- 0
  for (r in pend) {
    full <- load_result(dir, r$id)
    if (is.null(full)) next
    spec <- full$object$spec
    if (!is.null(progress)) progress(r$title)
    rdir <- file.path(dir, "resultados")
    # cada resultado se rehace con su filtro (los antiguos, que no lo guardaban, con los datos de ahora)
    receta <- if (!is.null(full$filtro) && !is.null(original)) filtro_receta(recipe, full$filtro) else recipe
    ok <- tryCatch({
      if (is.null(spec)) stop(t_("sin receta"))
      d <- if (!is.null(full$filtro) && !is.null(original)) apply_recipe(original, receta, dir) else actuales
      prov <- if (identical(full$kind, "tabla")) tabla_proveedor(spec$type, spec$tabla)
      if (!is.null(prov)) {
        # tabla de un análisis de Analizar (efectos marginales, asociaciones…): se rehace la red y su tabla
        if (isTRUE(spec$auto_title)) spec$title <- default_net_title(d, spec)
        net <- suppressWarnings(suppressMessages(net_build(d, spec)))
        tab <- prov$df(d, net, spec, prov$tipos_spec(spec))
        if (is.null(tab)) stop(t_("sin tabla"))
        full$title <- paste0(prov$resultado, " · ", spec$title %||% "")
        full$object$table <- tab; full$object$subtitle <- spec$title %||% ""
        full$object$stats <- prov$nota(d, net, spec)
        full$object$spec <- spec
        save_table_png(tab, full$title, file.path(rdir, paste0(r$id, ".png")))
      } else if (full$kind %in% c("grafico", "tabla")) {
        x <- explore_from_spec(d, spec)
        if (!is.null(x$error)) stop(x$error)
        full$title <- x$title
        full$object$table <- if (isTRUE(spec$completa) && identical(x$kind, "cruces")) cruces_completa(x, spec) else x$table
        full$object$subtitle <- x$subtitle; full$object$stats <- x$stats
        png <- file.path(rdir, paste0(r$id, ".png"))
        if (full$kind == "grafico" && !is.null(x$plot)) {
          save_plot_png(x$plot, png)
          full$object$fig <- tryCatch(plotly_figure_json(to_plotly(x)), error = function(e) "")
        } else if (full$kind == "tabla") {
          save_table_png(x$table, x$title, png)
        }
      } else if (identical(full$kind, "red")) {
        if (isTRUE(spec$auto_title)) spec$title <- default_net_title(d, spec)
        net <- suppressWarnings(suppressMessages(net_build(d, spec)))
        h <- file.path(rdir, paste0(r$id, ".html"))
        out <- net_render(net, h, file.path(rdir, paste0(r$id, ".png")))
        full$html <- basename(h)
        full$title <- spec$title %||% full$title
        full$object$spec <- spec
        full$object$summary <- net_summary(net)
      }
      TRUE
    }, error = function(e) FALSE)
    if (ok) n <- n + 1
    full$data_hash <- hash
    if (ok && !is.null(original)) full$nota <- filtro_nota(original, receta, dir)
    if (identical(full$kind, "grafico") && is.null(full$object$fig)) full$object$fig <- ""
    # las versiones de otros colores se rehacen después con los datos nuevos
    if (ok) { full$object$figs <- NULL; unlink(Sys.glob(file.path(rdir, paste0(r$id, "__*.png")))) }
    saveRDS(full, file.path(rdir, paste0(r$id, ".rds")))
  }
  invisible(n)
}

# Colores de los gráficos en informes y presentaciones -------------------------------------------
# Cada gráfico de un informe puede llevar otra paleta (e$style$palette). Se guarda una versión
# por paleta: imagen resultados/<id>__<paleta>.png y figura interactiva en object$figs.
palette_png <- function(dir, id, pal = NULL) {
  if (!is.null(pal) && !identical(pal, "netcoin") && grepl("^[a-z]+$", pal)) {
    f <- file.path(dir, "resultados", paste0(id, "__", pal, ".png"))
    if (file.exists(f)) return(f)
  }
  file.path(dir, "resultados", paste0(id, ".png"))
}

palette_variant <- function(dir, id, pal, d, original = NULL, recipe = NULL) {
  if (is.null(pal) || identical(pal, "netcoin") || !pal %in% names(chart_palettes)) return(FALSE)
  full <- load_result(dir, id)
  if (is.null(full) || !identical(full$kind, "grafico") || is.null(full$object$spec)) return(FALSE)
  png <- file.path(dir, "resultados", paste0(id, "__", pal, ".png"))
  if (file.exists(png) && !is.null(full$object$figs[[pal]])) return(FALSE)
  if (!is.null(full$filtro) && !is.null(original))
    d <- tryCatch(apply_recipe(original, filtro_receta(recipe, full$filtro), dir), error = function(e) d)
  ok <- with_palette(pal, tryCatch({
    x <- explore_from_spec(d, full$object$spec)
    save_plot_png(x$plot, png)
    full$object$figs[[pal]] <- tryCatch(plotly_figure_json(to_plotly(x)), error = function(e) "")
    TRUE
  }, error = function(e) FALSE))
  if (ok) saveRDS(full, file.path(dir, "resultados", paste0(id, ".rds")))
  ok
}

# Crea las versiones de color que usan los documentos del proyecto. Devuelve cuántas ha hecho.
ensure_palette_variants <- function(dir, d, original = NULL, recipe = NULL) {
  n <- 0
  for (id in list_documents(dir)$id) {
    doc <- tryCatch(load_document(dir, id), error = function(e) NULL)
    for (p in doc$pages) for (e in p$elements) {
      pal <- e$style$palette
      if (identical(e$kind, "result") && !is.null(pal) && isTRUE(palette_variant(dir, e$ref %||% "", pal, d, original, recipe))) n <- n + 1
    }
  }
  n
}
