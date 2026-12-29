# Informes y diapositivas -------------------------------------------------------------------
# Un documento es una lista (se guarda como JSON):
#   list(id, title, type = "slides" | "report", mode = "free" | "blocks",
#        theme = "clasico" | "claro" | "profesional" | "divertido" | "academico" (ver themes.R),
#        pages = list(list(id, kind, bg, elements = list(...))))
# Cada elemento: list(id, kind = "text" | "shape" | "image" | "result",
#   x, y, w, h (en puntos: la diapositiva mide 960 × 540 y la página A4 595 × 842),
#   text, style = list(size, bold, italic, color, align, bg), ref (id del resultado),
#   src (imagen subida), vars (en una tabla conjunta, las variables que enseña; sin él, todas))

page_size <- function(type) if (identical(type, "report")) c(w = 595, h = 842) else c(w = 960, h = 540)

el <- function(kind, x, y, w, h, ...) {
  c(list(id = substr(gsub("-", "", new_id()), 1, 10), kind = kind, x = x, y = y, w = w, h = h), list(...))
}

txt_style <- function(size = 18, bold = FALSE, color = "#000000", align = "left", bg = NULL, italic = FALSE) {
  compact(list(size = size, bold = bold, italic = italic, color = color, align = align, bg = bg))
}

new_document <- function(title, type = "slides", theme = "clasico") {
  pages <- if (type == "report") list(page_template("portada", "report", title, theme))
           else list(page_template("portada", "slides", title, theme), page_template("contenido", "slides", theme = theme))
  list(id = substr(gsub("-", "", new_id()), 1, 12), title = title, type = type, mode = "free", theme = theme,
       page_numbers = TRUE, created = now_utc(), modified = now_utc(), pages = pages)
}

# Validación del documento ---------------------------------------------------------------------
# El JSON del documento lo manda el cliente (o viene dentro de un .caring), así que no se fía de
# nada: clean_document() lo reconstruye campo a campo con valores válidos (colores #RRGGBB, números
# acotados, listas cerradas, ids hexadecimales) y descarta el resto. Se aplica al guardar, al leer
# y al exportar; limpiar un documento ya limpio no lo cambia.
doc_kinds <- c("text", "shape", "image", "result")
doc_aligns <- c("left", "center", "right", "justify")
doc_image_re <- "^[a-f0-9]+\\.(png|jpg|jpeg|gif|svg|webp)$"

v_num <- function(x, lo = -1e4, hi = 1e4) {
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x)) return(NULL)
  min(max(x, lo), hi)
}
v_text <- function(x, max = 1e6) if (is.character(x) && length(x) == 1 && !is.na(x)) substr(x, 1, max)
v_flag <- function(x) if (is.logical(x) && length(x) == 1 && !is.na(x)) x
v_choice <- function(x, ok) if (is.character(x) && length(x) == 1 && !is.na(x) && x %in% ok) x
v_hex <- function(x, max = 64) if (is.character(x) && length(x) == 1 && !is.na(x) && nchar(x) <= max && grepl("^[a-f0-9]+$", x)) x
v_rgb <- function(x) if (is.character(x) && length(x) == 1 && !is.na(x) && grepl("^#[0-9A-Fa-f]{6}$", x)) x
v_color <- function(x) if (is.character(x) && length(x) == 1 && !is.na(x) && (grepl("^#[0-9A-Fa-f]{6}$", x) || identical(x, "transparent"))) x
# Nombres de variables: siempre una lista (con uno solo, el JSON también debe llevar una lista)
v_names <- function(x, max = 2000) {
  if (!is.list(x) && !is.character(x)) return(NULL)
  x <- unique(unlist(lapply(utils::head(as.list(x), max), v_text, max = 300)))
  if (length(x)) as.list(x)
}

# La parte que enseña un elemento de una variable que no cabe en una página: c(cuál, de cuántas)
v_trozo <- function(x) {
  x <- unlist(x)
  if (length(x) == 2 && is.numeric(x) && !anyNA(x) && all(x == round(x)) && x[1] >= 1 && x[1] <= x[2] && x[2] <= 100) as.list(x)
}

# Título de un resultado: texto sin caracteres de control (se escapa al mostrarlo y al exportarlo).
clean_title <- function(x, max = 300) {
  x <- if (is.character(x) && length(x) == 1 && !is.na(x)) x else ""
  substr(gsub("[[:cntrl:]]", "", x), 1, max)
}

clean_style <- function(s) {
  if (!is.list(s)) return(NULL)
  compact(list(
    size = v_num(s$size, 1, 1000), bold = v_flag(s$bold), italic = v_flag(s$italic),
    color = v_color(s$color), align = v_choice(s$align, doc_aligns), bg = v_color(s$bg),
    shape = v_choice(s$shape, c("rect", "elipse", names(shape_points))),
    radius = v_num(s$radius, 0, 1000),
    palette = v_choice(s$palette, names(chart_palettes))))
}

clean_runs <- function(runs) {
  if (!is.list(runs)) return(NULL)
  runs <- lapply(runs, function(r) if (is.list(r)) list(t = v_text(r$t) %||% "", m = v_rgb(r$m)))
  unname(Filter(Negate(is.null), runs))
}

clean_element <- function(e) {
  if (!is.list(e)) return(NULL)
  kind <- v_choice(e$kind, doc_kinds)
  if (is.null(kind)) return(NULL)
  role <- v_text(e$role, 40)
  src <- v_text(e$src, 100)
  compact(list(
    id = v_hex(e$id, 32) %||% substr(gsub("-", "", new_id()), 1, 10), kind = kind,
    role = if (!is.null(role) && grepl("^[A-Za-z_]+$", role)) role, pinned = v_flag(e$pinned),
    x = v_num(e$x) %||% 0, y = v_num(e$y) %||% 0, w = v_num(e$w, 0) %||% 0, h = v_num(e$h, 0) %||% 0,
    text = v_text(e$text), runs = clean_runs(e$runs), style = clean_style(e$style),
    ref = v_hex(e$ref), vars = v_names(e$vars), cols = v_names(e$cols), trozo = v_trozo(e$trozo), src = if (!is.null(src) && grepl(doc_image_re, src)) src))
}

clean_page <- function(p) {
  if (!is.list(p)) return(NULL)
  kind <- v_text(p$kind, 30)
  els <- if (is.list(p$elements)) unname(Filter(Negate(is.null), lapply(p$elements, clean_element))) else list()
  compact(list(id = v_hex(p$id, 32) %||% substr(gsub("-", "", new_id()), 1, 10),
               kind = if (!is.null(kind) && grepl("^[a-z_]+$", kind)) kind,
               bg = v_color(p$bg), elements = els))
}

clean_document <- function(doc) {
  id <- if (is.list(doc)) v_hex(doc$id)
  type <- if (is.list(doc)) v_choice(doc$type, c("slides", "report"))
  if (is.null(id) || is.null(type) || !is.list(doc$pages)) stop(t_("Documento no válido"))
  compact(list(
    id = id, title = v_text(doc$title, 500) %||% "", type = type,
    mode = v_choice(doc$mode, c("free", "blocks")) %||% "free", theme = v_choice(doc$theme, names(caring_themes)),
    page_numbers = v_flag(doc$page_numbers), created = v_text(doc$created, 40), modified = v_text(doc$modified, 40),
    pages = unname(Filter(Negate(is.null), lapply(doc$pages, clean_page)))))
}

doc_path <- function(dir, id) {
  if (!grepl("^[a-f0-9]+$", id)) stop(t_("Documento no válido"))
  file.path(dir, "informes", paste0(id, ".json"))
}

save_document <- function(dir, doc) {
  dir.create(file.path(dir, "informes"), showWarnings = FALSE)
  doc <- clean_document(doc)
  doc$modified <- now_utc()
  jsonlite::write_json(doc, doc_path(dir, doc$id), auto_unbox = TRUE, null = "null", digits = NA, pretty = FALSE)
  invisible(doc$id)
}

load_document <- function(dir, id) {
  clean_document(jsonlite::read_json(doc_path(dir, id), simplifyVector = FALSE))
}

list_documents <- function(dir) {
  f <- list.files(file.path(dir, "informes"), pattern = "\\.json$", full.names = TRUE)
  vacio <- data.frame(id = character(), title = character(), type = character(), modified = character())
  if (!length(f)) return(vacio)
  r <- lapply(f, function(x) {
    d <- tryCatch(jsonlite::read_json(x, simplifyVector = FALSE), error = function(e) NULL)
    id <- v_hex(d$id); type <- v_choice(d$type, c("slides", "report"))
    if (is.null(id) || is.null(type)) return(NULL)
    data.frame(id = id, title = v_text(d$title, 500) %||% "", type = type, modified = v_text(d$modified, 40) %||% "")
  })
  r <- Filter(Negate(is.null), r)
  if (!length(r)) return(vacio)
  r <- do.call(rbind, r)
  r[order(r$modified, decreasing = TRUE), ]
}

delete_document <- function(dir, id) unlink(doc_path(dir, id))

# Imágenes subidas al editor
image_dir <- function(dir) file.path(dir, "informes", "img")

save_image <- function(dir, path, name) {
  ext <- tolower(tools::file_ext(name))
  if (!ext %in% c("png", "jpg", "jpeg", "gif", "svg", "webp")) stop(t_("Formato de imagen no admitido."))
  dir.create(image_dir(dir), showWarnings = FALSE, recursive = TRUE)
  id <- paste0(substr(gsub("-", "", new_id()), 1, 12), ".", ext)
  file.copy(path, file.path(image_dir(dir), id))
  id
}

image_file <- function(dir, src) {
  if (is.null(src) || !grepl("^[a-f0-9]+\\.(png|jpg|jpeg|gif|svg|webp)$", src)) return(NULL)
  f <- file.path(image_dir(dir), src)
  if (file.exists(f)) f else NULL
}

mime_of <- function(f) {
  switch(tolower(tools::file_ext(f)), png = "image/png", jpg = , jpeg = "image/jpeg", gif = "image/gif",
         svg = "image/svg+xml", webp = "image/webp", "application/octet-stream")
}

# Recursos que necesita el editor para pintar resultados e imágenes (data URIs).
editor_assets <- function(dir, results) {
  res <- lapply(results, function(r) {
    png <- file.path(dir, "resultados", paste0(r$id, ".png"))
    full <- load_result(dir, r$id)
    tab_html <- if (identical(r$kind, "tabla") && !is.null(full$object$table))
      as.character(html_table(full$object$table)) else NULL
    fig <- full$object$fig
    # en una tabla conjunta y en un cruce, las variables que se pueden elegir (nombre y lo que pone su encabezado) y, en
    # los cruces, las columnas de cada una (para quitarlas en el editor) y las que se veían al añadirlo
    tab <- if (!is.null(tab_html)) tabla_con_bloques(full$object)
    bloques <- attr(tab, "bloques", exact = TRUE)
    cv <- attr(tab, "col_vars", exact = TRUE)
    # en el HTML, las columnas con asteriscos son dos: se cuentan las casillas que ocupa cada una
    ancho <- if (length(cv)) 1L + seq_along(cv) %in% columnas_marcadas(tab)
    ini <- cumsum(c(0L, ancho))[seq_along(ancho)]
    columnas <- lapply(unique(cv[nzchar(cv)]), function(v) {
      j <- which(cv == v); sup <- attr(tab, "cab_superior", exact = TRUE)
      i <- unlist(lapply(j, function(k) ini[k] + seq_len(ancho[k]) - 1L))
      list(v = v, t = sup$texto[match(j[1], sup$desde)], i = as.list(as.integer(i)))       # casillas, contadas desde 0
    })
    cruce <- length(columnas) > 0
    list(id = r$id, kind = r$kind, title = r$title, nota = full$nota,
         bloques = if (length(bloques) > 1 || (cruce && length(bloques))) unname(Map(function(v, t) list(v = v, t = t), bloques,
                                                       as.character(tab[[1]][attr(tab, "cabeceras", exact = TRUE)]))),
         columnas = if (cruce) columnas,
         visibles = if (cruce && isTRUE(full$object$spec$completa)) as.list(unlist(full$object$spec$cols)),
         leyenda = if (cruce) !is.null(leyenda_marcas(tab)),
         # los resultados guardados antes de cambiar el nombre de los pasos llevan el antiguo
         source = switch(r$source %||% "", Explorar = "Tablas", Analizar = "Análisis", r$source),
         png = if (file.exists(png)) data_uri(png, "image/png"), html = tab_html,
         fig = if (identical(r$kind, "grafico") && is.character(fig) && nzchar(fig)) figura_compacta(fig),
         figs = if (identical(r$kind, "grafico") && length(full$object$figs))
           lapply(Filter(function(x) is.character(x) && nzchar(x), full$object$figs), figura_compacta),
         pngs = if (identical(r$kind, "grafico")) {
           v <- Sys.glob(file.path(dir, "resultados", paste0(r$id, "__*.png")))
           if (length(v)) stats::setNames(lapply(v, data_uri, "image/png"), sub(".*__(.*)\\.png$", "\\1", basename(v)))
         },
         interactive = identical(r$kind, "red"))
  })
  names(res) <- vapply(results, `[[`, "", "id")
  imgs <- list.files(image_dir(dir), full.names = TRUE)
  img <- lapply(imgs, function(f) data_uri(f, mime_of(f)))
  names(img) <- basename(imgs)
  list(results = res, images = img)
}

# Exportación ---------------------------------------------------------------------------

# Solo #RRGGBB o «transparent»: cualquier otra cosa (p. ej. un intento de salirse del atributo) da el valor por defecto.
css_color <- function(x, default = "#000000") v_color(x) %||% default

# HTML autocontenido. Las redes se incluyen interactivas.
# Lee un fichero de texto tal cual (en bytes) como UTF-8. En Windows, readLines() se come los bytes
# 0x1A (Ctrl+Z) que plotly.min.js lleva dentro de una cadena (la cabecera de un PNG): el script queda
# con una comilla sin cerrar y los graficos de las presentaciones no se dibujan.
leer_texto <- function(f) {
  x <- rawToChar(readBin(f, "raw", file.size(f)))
  Encoding(x) <- "UTF-8"
  x
}

export_html <- function(dir, doc, file, present = FALSE, static = FALSE, interactive = present) {
  doc <- clean_document(doc)           # segunda barrera: el documento puede venir de un .caring o del cliente
  doc <- paginar_documento(dir, doc, "html")   # las tablas que no caben, en páginas de continuación
  sz <- page_size(doc$type)
  nets <- list()
  figs <- list()                     # gráficos interactivos (solo en el modo Presentar)
  slides <- doc$type == "slides"
  page_html <- function(p, i) {
    els <- lapply(p$elements, function(e) {
      st <- sprintf("left:%spx;top:%spx;width:%spx;height:%spx;",
                    v_num(e$x) %||% 0, v_num(e$y) %||% 0, v_num(e$w, 0) %||% 0, v_num(e$h, 0) %||% 0)
      inner <- switch(e$kind,
        text = {
          s <- e$style %||% list()
          sprintf('<div class="t" style="font-size:%spx;font-weight:%s;font-style:%s;color:%s;text-align:%s;%s">%s</div>',
                  v_num(s$size, 1, 1000) %||% 18, if (isTRUE(s$bold)) 700 else 400, if (isTRUE(s$italic)) "italic" else "normal",
                  css_color(s$color), v_choice(s$align, doc_aligns) %||% "left",
                  if (!is.null(v_color(s$bg))) paste0("background:", s$bg, ";") else "",
                  text_html(e))
        },
        shape = sprintf('<div style="width:100%%;height:100%%;background:%s;%s"></div>',
                        css_color(e$style$bg, "#236CDB"), shape_css(v_choice(e$style$shape, c("rect", "elipse", names(shape_points))), v_num(e$style$radius, 0, 1000))),
        image = {
          f <- image_file(dir, e$src)
          if (is.null(f)) "" else sprintf('<img src="%s" style="width:100%%;height:100%%;object-fit:contain">', data_uri(f, mime_of(f)))
        },
        result = {
          r <- load_result(dir, e$ref %||% "")
          tab <- if (identical(r$kind, "tabla")) tabla_elemento(r, e)
          if (is.null(r) || (identical(r$kind, "tabla") && is.null(tab))) "" else if (identical(r$kind, "red")) {
            h <- file.path(dir, "resultados", paste0(r$id, ".html"))
            png <- file.path(dir, "resultados", paste0(r$id, ".png"))
            img <- if (file.exists(png)) sprintf('<img src="%s" style="width:100%%;height:100%%;object-fit:contain">', data_uri(png, "image/png")) else ""
            if (!static && file.exists(h)) {
              nets[[r$id]] <<- paste(readLines(h, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
              paste0(img, sprintf('<button class="net-open" onclick="openNet(\'%s\', event)">%s</button>', r$id, t_("Ver red interactiva")))
            } else img
          } else if (identical(r$kind, "tabla")) {
            tc <- table_colors(v_choice(e$style$palette, names(chart_palettes)))
            parte <- e$parte
            ley <- leyenda_marcas(tab)
            ajuste <- ""
            if (!is.null(parte$letra)) {                   # repartida o reducida: letra, márgenes y ancho de las etiquetas
              m <- medidas(parte$letra)
              ajuste <- sprintf("font-size:%spx;--px:%spx;--py:%spx;--c1:%spx;", parte$letra, m$lado, m$arriba,
                                floor(parte$anchos[1] - 2 * m$lado))
            }
            paste0('<div class="tbl', if (nzchar(ajuste)) " fit", '" style="', ajuste, '--th:', tc$head, ';--thc:', tc$head_text, '">',
                   as.character(html_table(tabla_de_parte(tab, parte %||% list()))),
                   if (!is.null(ley)) paste0('<div class="ley">', htmltools::htmlEscape(ley), "</div>"), "</div>")
          } else if (interactive && !static && is.character(r$object$fig) && nzchar(r$object$fig)) {
            pal <- v_choice(e$style$palette, names(chart_palettes))
            fg <- if (!is.null(pal) && is.character(r$object$figs[[pal]]) && nzchar(r$object$figs[[pal]])) r$object$figs[[pal]] else r$object$fig
            key <- paste0(r$id, "_", pal %||% "netcoin")
            figs[[key]] <<- figura_compacta(fg)
            sprintf('<div class="plt" data-fig="%s" role="img" aria-label="%s"></div>',
                    htmltools::htmlEscape(key, attribute = TRUE), htmltools::htmlEscape(r$title, attribute = TRUE))
          } else {
            png <- palette_png(dir, r$id, v_choice(e$style$palette, names(chart_palettes)))
            if (file.exists(png)) sprintf('<img src="%s" style="width:100%%;height:100%%;object-fit:contain">', data_uri(png, "image/png")) else ""
          }
        }, "")
      if (identical(e$kind, "result") && nzchar(inner)) inner <- con_nota_html(inner, load_result(dir, e$ref %||% "")$nota)
      if (identical(e$kind, "result") && !is.null(v_color(e$style$bg))) {
        st <- paste0(st, sprintf("background:%s;border-radius:%spx;padding:8px;box-sizing:border-box;",
                                 e$style$bg, v_num(e$style$radius, 0, 1000) %||% 0))
      }
      sprintf('<div class="el" style="%s">%s</div>', st, inner)
    })
    marca <- if (i == 1) brand_html(p$bg) else ""
    if (isTRUE(doc$page_numbers) && i > 1) {
      marca <- paste0(marca, sprintf('<div class="pnum %s" style="color:%s">%d</div>', if (slides) "right" else "center",
                                     if (is_light(css_color(p$bg, "#FFFFFF"))) "#555555" else "#FFFFFF", i))
    }
    sprintf('<section class="page" id="p%d" style="background:%s">%s%s</section>', i, css_color(p$bg, "#FFFFFF"),
            paste(unlist(els), collapse = "\n"), marca)
  }
  pages <- vapply(seq_along(doc$pages), function(i) page_html(doc$pages[[i]], i), "")
  fonts <- paste(readLines(app_file("www", "fonts", "roboto.css"), warn = FALSE), collapse = "\n")
  for (f in list.files(app_file("www", "fonts"), pattern = "woff2$")) {
    fonts <- gsub(paste0("url('", f, "')"), paste0("url('", data_uri(app_file("www", "fonts", f), "font/woff2"), "')"), fonts, fixed = TRUE)
  }
  css <- sprintf('
%s
body{margin:0;background:%s;font-family:Roboto,Arial,sans-serif}
.page{position:relative;width:%dpx;height:%dpx;margin:24px auto;box-shadow:0 2px 10px rgba(0,0,0,.15);overflow:hidden;transform-origin:top left}
.el{position:absolute;overflow:hidden}
.t{width:100%%;height:100%%;line-height:1.3;white-space:normal;box-sizing:border-box;padding:2px}
.tbl{width:100%%;height:100%%;overflow:auto;font-size:12px}
.plt{width:100%%;height:100%%}
.brand{position:absolute;right:16px;bottom:12px;display:flex;align-items:center;gap:6px;font-size:11px;z-index:50;pointer-events:none}
.brand img{height:20px;width:auto;display:block}
.pnum{position:absolute;bottom:12px;font-size:12px;z-index:40}.pnum.right{right:16px}.pnum.center{left:0;right:0;text-align:center}
.mk{border-radius:2px;padding:0 1px}
.c-table{width:100%%;border-collapse:collapse}.c-table th{background:var(--th,#236CDB);color:var(--thc,#fff);padding:4px 8px;text-align:left}
.c-table td{padding:4px 8px;border-top:1px solid #E3E3E3}.c-table .num{text-align:right}
.c-table th.par{text-align:center}.c-table td.con-ast{padding-right:0!important}.c-table td.col-ast{padding-left:0!important;width:1%%}
.c-table tr.grp td{font-weight:700;background:#F7FAFF}.c-table td.sig{font-style:italic}.c-table th.gh{text-align:center}
.c-table th.bloque,.c-table td.bloque{border-left:2px solid #9E9E9E}
.tbl.fit .c-table th,.tbl.fit .c-table td{padding:var(--py) var(--px);white-space:nowrap}
.tbl.fit .c-table td:first-child{white-space:normal;min-width:var(--c1)}
.ley{font-size:8px;line-height:1.25;color:#555555;margin-top:4px}
.net-open{position:absolute;right:6px;bottom:6px;background:#236CDB;color:#fff;border:0;border-radius:5px;padding:6px 10px;font:inherit;font-size:13px;cursor:pointer}
.net-open:hover{background:#1257C2}
#netbox{position:fixed;inset:0;background:rgba(0,0,0,.6);display:none;z-index:99;padding:3vh 3vw}
#netbox.on{display:block}#netbox iframe{width:100%%;height:100%%;border:0;background:#fff;border-radius:5px}
#netbox button{position:absolute;top:calc(3vh - 14px);right:calc(3vw - 14px);width:32px;height:32px;border-radius:50%%;border:0;background:#fff;font-size:18px;cursor:pointer}
@media print{.net-open{display:none}.tbl{overflow:hidden}}
@media print{body{background:#fff}.page{margin:0;box-shadow:none;page-break-after:always}}
@page{size:%dpx %dpx;margin:0}
%s',
    fonts, if (present) "#000" else "#E3E3E3", sz["w"], sz["h"], sz["w"], sz["h"],
    if (present) ".page{display:none;margin:0;position:absolute;top:0;left:0}.page.on{display:block}" else "")
  js <- if (present) sprintf('
<script>
var ps=document.querySelectorAll(".page"),i=0,W=%d,H=%d;
function fit(){var s=Math.min(innerWidth/W,innerHeight/H);ps.forEach(function(p){p.style.transform="translate("+((innerWidth-W*s)/2)+"px,"+((innerHeight-H*s)/2)+"px) scale("+s+")"})}
function show(n){i=Math.max(0,Math.min(ps.length-1,n));ps.forEach(function(p,k){p.classList.toggle("on",k===i)});if(window.drawPlots)drawPlots(ps[i])}
addEventListener("keydown",function(e){if(["ArrowRight","PageDown"," "].indexOf(e.key)>=0)show(i+1);if(["ArrowLeft","PageUp"].indexOf(e.key)>=0)show(i-1)});
addEventListener("click",function(e){if(!e.target.closest("#netbox")&&!e.target.closest(".net-open")&&!e.target.closest(".plt"))show(i+1)});
addEventListener("resize",fit);fit();show(0);
</script>', sz["w"], sz["h"]) else ""
  net_js <- if (length(nets)) paste0(
    '<div id="netbox"><button onclick="closeNet(event)" aria-label="', t_("Cerrar"), '">✕</button><iframe title="', t_("Red interactiva"), '"></iframe></div>',
    '<script>var NETS=', jsonlite::toJSON(nets, auto_unbox = TRUE), ';',
    'function openNet(id,e){e.stopPropagation();var b=document.getElementById("netbox");b.querySelector("iframe").srcdoc=NETS[id];b.classList.add("on")}',
    'function closeNet(e){e.stopPropagation();var b=document.getElementById("netbox");b.classList.remove("on");b.querySelector("iframe").srcdoc=""}',
    '</script>') else ""
  plt_js <- if (length(figs)) {
    lib <- list.files(system.file("htmlwidgets/lib/plotlyjs", package = "plotly"), pattern = "min\\.js$", full.names = TRUE)[1]
    loc <- system.file("htmlwidgets/lib/plotlyjs/locales/es.js", package = "plotly")
    paste0('<script>', gsub("</script", "<\\/script", leer_texto(lib), fixed = TRUE), '</script>',
           if (nzchar(loc)) paste0('<script>', leer_texto(loc), '</script>') else "",
           # las figuras llevan texto de los datos (etiquetas): «</» se escribe «<\/» para que nada cierre el <script>
           '<script>var FIGS={', gsub("</", "<\\/", paste0(vapply(seq_along(figs), function(i) {
             paste0(jsonlite::toJSON(names(figs)[i], auto_unbox = TRUE), ":", figs[[i]])
           }, ""), collapse = ","), fixed = TRUE), '};',
           # Cada gráfico se dibuja cuando su página está a la vista: en una diapositiva oculta
           # mide 0 × 0 y Plotly lo dejaría en blanco o deformado. show() llama a drawPlots().
           'function drawPlots(root){(root||document).querySelectorAll(".plt:not([data-drawn])").forEach(function(d){',
           'var f=FIGS[d.dataset.fig];if(!f)return;var el=d.parentNode;if(!el.clientWidth||!el.clientHeight)return;',
           'd.setAttribute("data-drawn","1");',
           'var L=Object.assign({},f.layout,{width:el.clientWidth,height:el.clientHeight,autosize:false});',
           'Plotly.newPlot(d,f.data,L,{displayModeBar:false,locale:"es",responsive:false})})}drawPlots();</script>')
  } else ""
  html <- paste0('<!DOCTYPE html><html lang="', idioma(), '"><head><meta charset="utf-8"><title>',
                 htmltools::htmlEscape(doc$title), '</title><style>', css, '</style></head><body>',
                 paste(pages, collapse = "\n"), net_js, plt_js, js, '</body></html>')
  writeLines(html, file, useBytes = TRUE)
  invisible(file)
}

export_pdf <- function(dir, doc, file) {
  tmp <- tempfile(fileext = ".html")
  on.exit(unlink(tmp))
  export_html(dir, doc, tmp, static = TRUE)
  sz <- page_size(doc$type)
  ok <- tryCatch({ html_to_pdf(leer_texto(tmp), file, sz[["w"]], sz[["h"]]); TRUE },
                 error = function(e) { message("PDF: ", conditionMessage(e)); FALSE })
  if (!ok) stop(t_("No se ha podido generar el PDF (hace falta Google Chrome o Chromium)."))
  invisible(file)
}

# HTML → PDF con Chrome. El HTML se escribe en una página en blanco (origen about:blank) y con los
# scripts desactivados; no se abre como file://. Así, aunque el documento llevara algo hostil, no podría
# incrustar archivos del equipo (<iframe src="file://…">) ni ejecutar código. El HTML estático de los
# documentos no necesita JavaScript.
html_to_pdf <- function(html, file, w, h) {
  b <- chromote::ChromoteSession$new()
  on.exit(b$close(), add = TRUE)
  b$Emulation$setScriptExecutionDisabled(value = TRUE)
  b$Page$setDocumentContent(b$Page$getFrameTree()$frameTree$frame$id, html)
  # espera a las tipografías y a las imágenes (todas van incrustadas)
  b$Runtime$evaluate("Promise.all([document.fonts.ready].concat(Array.from(document.images).map(function(i){return i.decode().catch(function(){})})))",
                     awaitPromise = TRUE, timeout_ = 60)
  r <- b$Page$printToPDF(printBackground = TRUE, preferCSSPageSize = TRUE,
                         paperWidth = w / 72, paperHeight = h / 72,
                         marginTop = 0, marginBottom = 0, marginLeft = 0, marginRight = 0)
  writeBin(base64enc::base64decode(r$data), file)
  invisible(file)
}

# PowerPoint 16:9. Las unidades del editor son puntos: 960 pt = 13,333 pulgadas.
export_pptx <- function(dir, doc, file) {
  doc <- paginar_documento(dir, clean_document(doc), "pptx")
  tpl <- app_file("templates", "caring_16x9.pptx")
  pp <- officer::read_pptx(tpl)
  inch <- function(v) as.numeric(v) / 72
  for (ip in seq_along(doc$pages)) {
    p <- doc$pages[[ip]]
    pp <- officer::add_slide(pp, layout = "Blank", master = "Office Theme")
    if (!is.null(p$bg) && !identical(toupper(p$bg), "#FFFFFF")) {
      pp <- officer::ph_with(pp, officer::block_list(officer::fpar("")),
                             location = officer::ph_location(left = 0, top = 0, width = 13.333, height = 7.5, bg = p$bg, geom = "rect"))
    }
    marca <- if (ip == 1) list(list(kind = "brand", bg = p$bg))
    if (isTRUE(doc$page_numbers) && ip > 1) {
      claro <- is_light(css_color(p$bg, "#FFFFFF"))
      sz <- page_size(doc$type)
      pp <- officer::ph_with(pp, officer::fpar(officer::ftext(as.character(ip),
               officer::fp_text(font.size = 9, color = if (claro) "#555555" else "#FFFFFF", font.family = "Arial")),
               fp_p = officer::fp_par(text.align = "right")),
               location = officer::ph_location(left = inch(sz[["w"]] - 16 - 60), top = inch(sz[["h"]] - 12 - 20), width = inch(60), height = inch(20)))
    }
    for (e in c(p$elements, marca)) {
      if (identical(e$kind, "brand")) {
        # «Elaborado con caring2» en la primera diapositiva (no es un elemento editable)
        claro <- is_light(css_color(e$bg, "#FFFFFF"))
        psz <- page_size(doc$type)
        pp <- officer::ph_with(pp, officer::fpar(officer::ftext(t_("Elaborado con"),
                 officer::fp_text(font.size = 9, color = if (claro) "#555555" else "#FFFFFF", font.family = "Arial")),
                 fp_p = officer::fp_par(text.align = "right")),
                 location = officer::ph_location(left = inch(psz[["w"]] - 16 - 66 - 96), top = inch(psz[["h"]] - 12 - 22), width = inch(92), height = inch(22)))
        pp <- officer::ph_with(pp, officer::external_img(brand_logo(claro), width = inch(66), height = inch(20)),
                               location = officer::ph_location(left = inch(psz[["w"]] - 16 - 66), top = inch(psz[["h"]] - 12 - 20),
                                                               width = inch(66), height = inch(20)), use_loc_size = TRUE)
        next
      }
      loc_args <- list(left = inch(e$x), top = inch(e$y), width = inch(e$w), height = inch(e$h))
      if (e$kind == "shape") {
        forma <- e$style$shape %||% "rect"
        if (!identical(forma, "rect")) {
          img <- shape_png(e$w, e$h, forma, css_color(e$style$bg, "#236CDB"))
          pp <- officer::ph_with(pp, officer::external_img(img, width = inch(e$w), height = inch(e$h)),
                                 location = do.call(officer::ph_location, loc_args), use_loc_size = TRUE)
        } else if (isTRUE(as.numeric(e$style$radius %||% 0) > 0)) {
          # PowerPoint (vía officer) no tiene formas redondeadas: se dibujan como imagen.
          img <- rounded_png(e$w, e$h, as.numeric(e$style$radius), css_color(e$style$bg, "#236CDB"))
          pp <- officer::ph_with(pp, officer::external_img(img, width = inch(e$w), height = inch(e$h)),
                                 location = do.call(officer::ph_location, loc_args), use_loc_size = TRUE)
        } else {
          loc <- do.call(officer::ph_location, c(loc_args, list(bg = css_color(e$style$bg, "#236CDB"), geom = "rect")))
          pp <- officer::ph_with(pp, officer::block_list(officer::fpar("")), location = loc)
        }
      } else if (e$kind == "text") {
        loc <- do.call(officer::ph_location, c(loc_args, if (!is.null(e$style$bg)) list(bg = e$style$bg, geom = "rect")))
        pp <- officer::ph_with(pp, office_text(e), location = loc)
      } else if (e$kind == "image") {
        f <- image_file(dir, e$src)
        if (!is.null(f) && tolower(tools::file_ext(f)) %in% c("png", "jpg", "jpeg", "gif")) {
          pp <- officer::ph_with(pp, officer::external_img(f, width = inch(e$w), height = inch(e$h)),
                                 location = do.call(officer::ph_location, loc_args), use_loc_size = TRUE)
        }
      } else if (e$kind == "result") {
        r <- load_result(dir, e$ref %||% "")
        if (is.null(r)) next
        tab <- if (identical(r$kind, "tabla") && !is.null(r$object$table)) tabla_elemento(r, e)
        if (identical(r$kind, "tabla") && !is.null(r$object$table) && is.null(tab)) next
        if (!is.null(e$style$bg)) {
          card <- rounded_png(e$w, e$h, as.numeric(e$style$radius %||% 0), e$style$bg)
          pp <- officer::ph_with(pp, officer::external_img(card, width = inch(e$w), height = inch(e$h)),
                                 location = do.call(officer::ph_location, loc_args), use_loc_size = TRUE)
          e$x <- e$x + 8; e$y <- e$y + 8; e$w <- e$w - 16; e$h <- e$h - 16
          loc_args <- list(left = inch(e$x), top = inch(e$y), width = inch(e$w), height = inch(e$h))
        }
        if (length(r$nota) && nzchar(r$nota)) {
          e$h <- e$h - 16
          loc_args <- list(left = inch(e$x), top = inch(e$y), width = inch(e$w), height = inch(e$h))
          pp <- officer::ph_with(pp, officer::block_list(officer::fpar(officer::ftext(r$nota,
                   officer::fp_text(font.size = 8, color = "#555555", shading.color = "#FFFFFF", font.family = "Arial")))),
                   location = officer::ph_location(left = inch(e$x), top = inch(e$y + e$h), width = inch(e$w), height = inch(16)))
        }
        if (!is.null(tab)) {
          parte <- e$parte
          trozo <- tabla_de_parte(tab, parte %||% list())
          ft <- flextable_caring(trozo, e$style$palette)
          ft <- if (is.null(parte$letra)) encajar_flextable(ft, trozo, inch(e$w)) else ajustar_flextable(ft, parte, trozo)
          pp <- quiet_ft(officer::ph_with(pp, ft, location = do.call(officer::ph_location, loc_args)))
          ley <- leyenda_marcas(tab)
          if (!is.null(ley)) {                           # qué significan los asteriscos, debajo de la tabla
            fondo <- css_color(v_color(e$style$bg) %||% p$bg, "#FFFFFF")
            y <- e$y + (parte$alto_tabla %||% (flextable::flextable_dim(ft)$heights * 72)) + 2
            pp <- officer::ph_with(pp, officer::block_list(officer::fpar(officer::ftext(ley,
                     officer::fp_text(font.size = 8, color = if (is_light(fondo)) "#555555" else "#FFFFFF", font.family = "Arial")))),
                     location = officer::ph_location(left = inch(e$x), top = inch(y), width = inch(e$w), height = inch(alto_leyenda(ley, e$w))))
          }
        } else {
          png <- palette_png(dir, r$id, e$style$palette)
          if (file.exists(png)) {
            fit <- fit_image(png, e$w, e$h)
            pp <- officer::ph_with(pp, officer::external_img(png, width = inch(fit$w), height = inch(fit$h)),
                                   location = officer::ph_location(left = inch(e$x + fit$dx), top = inch(e$y + fit$dy),
                                                                   width = inch(fit$w), height = inch(fit$h)),
                                   use_loc_size = TRUE)
          }
        }
      }
    }
  }
  quiet_ft(print(pp, target = file))
  invisible(file)
}

# El pie de un resultado hecho con una submuestra, debajo de él y dentro de su caja
con_nota_html <- function(inner, nota) {
  if (!length(nota) || !nzchar(nota)) return(inner)
  paste0('<div style="display:flex;flex-direction:column;width:100%;height:100%">',
         '<div style="flex:1 1 0;min-height:0;position:relative">', inner, "</div>",
         '<div class="nota" style="flex:0 0 auto;font-size:11px;line-height:16px;color:#555555;background:#FFFFFF;text-align:right;padding:0 4px">',
         htmltools::htmlEscape(nota), "</div></div>")
}

# Formas del editor ----------------------------------------------------------------------------
# Vértices (en tanto por uno del ancho y alto) de cada forma; la elipse se dibuja aparte.
shape_points <- list(
  triangulo = c(0.5, 0, 1, 1, 0, 1),
  rombo = c(0.5, 0, 1, 0.5, 0.5, 1, 0, 0.5),
  hexagono = c(0.25, 0, 0.75, 0, 1, 0.5, 0.75, 1, 0.25, 1, 0, 0.5),
  estrella = c(0.5, 0, 0.61, 0.35, 0.98, 0.35, 0.68, 0.57, 0.79, 0.91, 0.5, 0.7, 0.21, 0.91, 0.32, 0.57, 0.02, 0.35, 0.39, 0.35),
  flecha = c(0, 0.3, 0.65, 0.3, 0.65, 0, 1, 0.5, 0.65, 1, 0.65, 0.7, 0, 0.7)
)

shape_css <- function(shape = NULL, radius = 0) {
  shape <- shape %||% "rect"
  if (identical(shape, "elipse")) return("border-radius:50%")
  pts <- shape_points[[shape]]
  if (is.null(pts)) return(sprintf("border-radius:%spx", as.numeric(radius %||% 0)))
  m <- matrix(pts, ncol = 2, byrow = TRUE)
  paste0("clip-path:polygon(", paste0(m[, 1] * 100, "% ", m[, 2] * 100, "%", collapse = ","), ")")
}

# Forma como imagen PNG transparente (PowerPoint no las tiene vía officer).
shape_png <- function(w, h, shape, color) {
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = max(2, round(w * 2)), height = max(2, round(h * 2)), bg = "transparent")
  grid::grid.newpage()
  if (identical(shape, "elipse")) {
    t <- seq(0, 2 * pi, length.out = 200)
    grid::grid.polygon(0.5 + 0.5 * cos(t), 0.5 + 0.5 * sin(t), gp = grid::gpar(fill = color, col = NA))
  } else {
    m <- matrix(shape_points[[shape]] %||% c(0, 0, 1, 0, 1, 1, 0, 1), ncol = 2, byrow = TRUE)
    grid::grid.polygon(m[, 1], 1 - m[, 2], gp = grid::gpar(fill = color, col = NA))
  }
  grDevices::dev.off()
  f
}

# Forma (rectángulo redondeado o círculo) como imagen PNG transparente.
rounded_png <- function(w, h, radius, color) {
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = max(2, round(w * 2)), height = max(2, round(h * 2)), bg = "transparent")
  grid::grid.newpage()
  r <- min(radius, w / 2, h / 2) / min(w, h)
  grid::grid.roundrect(width = grid::unit(1, "npc"), height = grid::unit(1, "npc"),
                       r = grid::unit(r, "snpc"), gp = grid::gpar(fill = color, col = NA))
  grDevices::dev.off()
  f
}

# ¿Color claro? (para pasar a negro los textos claros al exportar a Word, que siempre es blanco)
is_light <- function(col) {
  if (is.null(col) || !nzchar(col)) return(FALSE)
  rgb <- tryCatch(grDevices::col2rgb(col)[, 1] / 255, error = function(e) c(0, 0, 0))
  sum(c(0.299, 0.587, 0.114) * rgb) > 0.6
}

office_text <- function(e) {
  s <- e$style %||% list()
  props <- officer::fp_text(font.size = as.numeric(s$size %||% 18), bold = isTRUE(s$bold), italic = isTRUE(s$italic),
                            color = css_color(s$color), font.family = "Roboto")
  par <- officer::fp_par(text.align = switch(s$align %||% "left", center = "center", right = "right", justify = "justify", "left"))
  pars <- text_paragraphs(e)
  do.call(officer::block_list, lapply(pars, function(segs) {
    trozos <- lapply(segs, function(g) officer::ftext(g$t, if (!is.null(g$m)) update(props, shading.color = g$m) else props))
    do.call(officer::fpar, c(trozos, list(fp_p = par)))
  }))
}

# Texto de un elemento en párrafos; cada párrafo, trozos list(t = texto, m = color del subrayado o NULL).
text_paragraphs <- function(e) {
  runs <- e$runs
  if (!length(runs)) runs <- list(list(t = e$text %||% "", m = NULL))
  pars <- list(list())
  for (r in runs) {
    m <- r$m
    if (!is.null(m) && !grepl("^#[0-9A-Fa-f]{6}$", m)) m <- NULL
    partes <- strsplit(as.character(r$t %||% ""), "\n", fixed = TRUE)[[1]]
    if (grepl("\n$", r$t %||% "")) partes <- c(partes, "")
    if (!length(partes)) next
    for (k in seq_along(partes)) {
      if (k > 1) pars[[length(pars) + 1]] <- list()
      if (nzchar(partes[k])) pars[[length(pars)]][[length(pars[[length(pars)]]) + 1]] <- list(t = partes[k], m = m)
    }
  }
  lapply(pars, function(p) if (length(p)) p else list(list(t = "", m = NULL)))
}

text_html <- function(e) {
  pars <- text_paragraphs(e)
  paste(vapply(pars, function(segs) paste(vapply(segs, function(g) {
    t <- htmltools::htmlEscape(g$t)
    if (is.null(g$m)) t else sprintf('<span class="mk" style="background:%s">%s</span>', g$m, t)
  }, ""), collapse = ""), ""), collapse = "<br>")
}

# Ajusta una imagen a una caja manteniendo proporciones.
fit_image <- function(png, w, h) {
  dims <- tryCatch({
    con <- file(png, "rb"); on.exit(close(con))
    hdr <- readBin(con, "raw", 24)
    c(sum(as.integer(hdr[17:20]) * 256^(3:0)), sum(as.integer(hdr[21:24]) * 256^(3:0)))
  }, error = function(e) c(w, h))
  ratio <- dims[1] / dims[2]
  if (w / h > ratio) { nh <- h; nw <- h * ratio } else { nw <- w; nh <- w / ratio }
  list(w = nw, h = nh, dx = (w - nw) / 2, dy = (h - nh) / 2)
}

# Word: los elementos se colocan en orden de lectura (página, de arriba abajo). Una página del documento con una
# tabla que no cabe en vertical va entera apaisada (es una sección de Word).
export_docx <- function(dir, doc, file) {
  dx <- officer::read_docx()
  # Pie de la primera página: «Elaborado con» y el logo de caring2; en las demás, el número de página
  marca <- officer::block_list(officer::fpar(
    officer::ftext("Elaborado con ", officer::fp_text(font.size = 8, color = "#555555", font.family = "Arial")),
    officer::external_img(brand_logo(TRUE), width = 0.75, height = 0.225),
    fp_p = officer::fp_par(text.align = "right")))
  pie <- if (isTRUE(doc$page_numbers)) {
    officer::block_list(officer::fpar(officer::run_word_field("PAGE", prop = officer::fp_text(font.size = 9, color = "#555555")),
                                      fp_p = officer::fp_par(text.align = "center")))
  } else officer::block_list(officer::fpar(""))
  # la marca va en el pie de la primera página, que es de la primera sección
  seccion <- function(orient, primera) officer::prop_section(page_size = officer::page_size(orient = orient), type = "nextPage",
                                                             footer_default = pie, footer_first = if (primera) marca)
  orient <- vapply(doc$pages, function(p) orientacion_word(tablas_de_pagina(dir, p)), "")
  cerradas <- 0L
  for (i in seq_along(doc$pages)) {
    p <- doc$pages[[i]]
    if (i > 1 && orient[i] == orient[i - 1]) dx <- officer::body_add_break(dx)
    else if (i > 1) {                                 # cambia la orientación: se cierra la sección (y salta de página)
      dx <- officer::body_end_block_section(dx, officer::block_section(seccion(orient[i - 1], cerradas == 0)))
      cerradas <- cerradas + 1L
    }
    els <- p$elements
    if (!length(els)) next
    ord <- order(vapply(els, function(e) as.numeric(e$y), 0), vapply(els, function(e) as.numeric(e$x), 0))
    for (e in els[ord]) {
      if (e$kind == "text" && nzchar(trimws(e$text %||% ""))) {
        size <- as.numeric(e$style$size %||% 12)
        if (size >= 26) {
          dx <- officer::body_add_par(dx, e$text, style = "heading 1")
        } else if (size >= 18 && isTRUE(e$style$bold)) {
          dx <- officer::body_add_par(dx, e$text, style = "heading 2")
        } else {
          e2 <- e; e2$style$color <- if (is_light(e$style$color)) "#000000" else e$style$color
          e2$style$size <- min(size, 12)
          for (fp in office_text(e2)) dx <- officer::body_add_fpar(dx, fp)
        }
      } else if (e$kind == "image") {
        f <- image_file(dir, e$src)
        if (!is.null(f) && tolower(tools::file_ext(f)) %in% c("png", "jpg", "jpeg", "gif")) {
          fit <- fit_image(f, 6.3 * 72, 6 * 72)
          dx <- officer::body_add_img(dx, f, width = fit$w / 72, height = fit$h / 72)
        }
      } else if (e$kind == "result") {
        r <- load_result(dir, e$ref %||% "")
        if (is.null(r)) next
        if (identical(r$kind, "tabla") && !is.null(r$object$table)) {
          tab <- tabla_elemento(r, e)
          if (is.null(tab)) next
          dx <- officer::body_add_par(dx, titulo_elemento(r, tab)$title, style = "table title")
          dx <- tabla_word(dx, tab, e$style$palette, orient[i])
        } else {
          png <- palette_png(dir, r$id, e$style$palette)
          if (file.exists(png)) {
            fit <- fit_image(png, 6.3 * 72, 6 * 72)
            dx <- officer::body_add_img(dx, png, width = fit$w / 72, height = fit$h / 72)
            dx <- officer::body_add_par(dx, r$title, style = "Image Caption")
          }
        }
        if (length(r$nota) && nzchar(r$nota)) dx <- officer::body_add_par(dx, r$nota, style = "Normal")
      }
    }
  }
  dx <- officer::body_set_default_section(dx, seccion(if (length(orient)) orient[length(orient)] else "portrait", cerradas == 0))
  quiet_ft(print(dx, target = file))
  invisible(file)
}

# Las tablas (data.frame) que lleva una página del documento.
tablas_de_pagina <- function(dir, p) {
  compact(lapply(p$elements, function(e) {
    if (!identical(e$kind, "result")) return(NULL)
    r <- load_result(dir, e$ref %||% "")
    if (!is.null(r) && identical(r$kind, "tabla") && !is.null(r$object$table) && nrow(r$object$table)) tabla_elemento(r, e)
  }))
}

# Marca «Elaborado con caring2» de la primera diapositiva: logo azul sobre fondos claros y
# blanco sobre fondos oscuros. No es un elemento del documento: no se puede borrar.
brand_logo <- function(light_bg = TRUE) app_file("www", "img", if (light_bg) "caring-logo-azul.png" else "caring-logo-blanco.png")

brand_html <- function(bg = NULL) {
  claro <- is_light(css_color(bg, "#FFFFFF"))
  sprintf('<div class="brand" style="color:%s"><span>Elaborado con</span><img src="%s" alt="caring2"></div>',
          if (claro) "#555555" else "#FFFFFF", data_uri(brand_logo(claro), "image/png"))
}

# Tablas del documento ----------------------------------------------------------------------------
# Las tablas de un informe o presentación (y la tabla de datos de cada gráfico), en el orden
# en que aparecen, para descargarlas en Excel o en Word. Una tabla conjunta repartida en varios elementos sale
# una sola vez, con todas las variables que enseña el documento.
doc_tables <- function(dir, doc) {
  out <- list(); vistos <- character()
  elementos <- unlist(lapply(doc$pages, function(p) Filter(function(e) identical(e$kind, "result"), p$elements)), recursive = FALSE)
  variables <- function(id, campo) {
    v <- lapply(Filter(function(e) identical(e$ref, id), elementos), `[[`, campo)
    if (all(lengths(v) > 0)) unique(unlist(v))          # NULL (todas) si algún elemento la enseña entera
  }
  for (k in seq_along(doc$pages)) {
    els <- Filter(function(e) identical(e$kind, "result"), doc$pages[[k]]$elements)
    if (!length(els)) next
    ord <- order(vapply(els, function(e) as.numeric(e$y %||% 0), 0), vapply(els, function(e) as.numeric(e$x %||% 0), 0))
    for (e in els[ord]) {
      id <- e$ref %||% ""
      if (id %in% vistos) next
      r <- load_result(dir, id)
      if (is.null(r) || is.null(r$object$table) || !nrow(r$object$table)) next
      tab <- tabla_elemento(r, list(vars = variables(id, "vars"), cols = variables(id, "cols")))
      if (is.null(tab)) next
      vistos <- c(vistos, id)
      rotulo <- titulo_elemento(r, tab)
      out[[length(out) + 1]] <- list(title = rotulo$title, subtitle = paste(Filter(nzchar, c(rotulo$subtitle %||% "", r$nota %||% "")), collapse = " · "), stats = r$object$stats %||% "",
                                     table = tab, page = k, kind = r$kind, palette = e$style$palette)
    }
  }
  out
}

export_tables_xlsx <- function(dir, doc, file) {
  tabs <- doc_tables(dir, doc)
  if (!length(tabs)) stop(t_("Este documento no tiene tablas ni gráficos con tabla."))
  wb <- openxlsx::createWorkbook()
  tit <- openxlsx::createStyle(textDecoration = "bold", fontSize = 13)
  sub <- openxlsx::createStyle(fontColour = "#555555", fontSize = 10, wrapText = FALSE)
  hs_de <- function(pal) { tc <- table_colors(pal); openxlsx::createStyle(textDecoration = "bold", fgFill = tc$head, fontColour = tc$head_text, border = "bottom", wrapText = TRUE) }
  tot <- openxlsx::createStyle(textDecoration = "bold", border = "top")
  centrada <- function(pal) { tc <- table_colors(pal); openxlsx::createStyle(textDecoration = "bold", fgFill = tc$head, fontColour = tc$head_text,
                                                                             halign = "center", valign = "center", wrapText = TRUE) }
  nota <- openxlsx::createStyle(fontColour = "#555555", fontSize = 10, wrapText = TRUE, valign = "top")
  usados <- character()
  for (i in seq_along(tabs)) {
    t <- tabs[[i]]
    hoja <- substr(gsub("[\\[\\]\\*\\?/\\\\:]", " ", paste0(i, " ", t$title)), 1, 31)
    hoja <- make.unique(c(usados, trimws(hoja)), sep = " ")[length(usados) + 1]
    usados <- c(usados, hoja)
    openxlsx::addWorksheet(wb, hoja)
    openxlsx::writeData(wb, hoja, t$title, startRow = 1); openxlsx::addStyle(wb, hoja, tit, rows = 1, cols = 1)
    openxlsx::writeData(wb, hoja, paste(c(t$subtitle, paste0(t_("Página %s", t$page), if (identical(t$kind, "grafico")) t_(" · tabla del gráfico"))), collapse = " · "), startRow = 2)
    openxlsx::addStyle(wb, hoja, sub, rows = 2, cols = 1)
    tab <- tabla_desdoblada(tabla_traducida(t$table))             # los asteriscos, en su propia columna
    marcas_cols <- which(attr(tab, "col_marcas", exact = TRUE) %||% logical())
    nh <- cabecera_xlsx(wb, hoja, tab, centrada(t$palette))        # tabla amplia: cabecera de varias filas
    if (nh > 0) openxlsx::writeData(wb, hoja, tab, startRow = 4 + nh, colNames = FALSE)
    else openxlsx::writeData(wb, hoja, tab, startRow = 4, headerStyle = hs_de(t$palette))
    antes <- 3L + max(nh, 1L)                                      # filas que hay antes de los datos
    nc <- ncol(tab)
    filas_tot <- which(as.character(tab[[1]]) %in% c("Total", "n", "Casos (n)", t_("Casos (n)"))) + antes
    if (length(filas_tot)) openxlsx::addStyle(wb, hoja, tot, rows = filas_tot, cols = seq_len(nc), gridExpand = TRUE, stack = TRUE)
    if (length(marcas_cols)) {                                     # el número a la derecha, sus marcas al lado, y un título para los dos
      sig <- attr(tab, "sig_celdas", exact = TRUE)
      cuerpo <- antes + seq_len(nrow(tab))
      openxlsx::addStyle(wb, hoja, openxlsx::createStyle(halign = "right"), rows = cuerpo, cols = setdiff(seq_len(nc)[-1], marcas_cols),
                         gridExpand = TRUE, stack = TRUE)
      openxlsx::addStyle(wb, hoja, openxlsx::createStyle(halign = "left", textDecoration = "bold"), rows = cuerpo, cols = marcas_cols,
                         gridExpand = TRUE, stack = TRUE)
      for (k in marcas_cols) {
        openxlsx::mergeCells(wb, hoja, cols = c(k - 1L, k), rows = antes)
        for (s in c(1, -1)) if (!is.null(sig) && length(f <- which(sign(sig[, k]) == s))) openxlsx::addStyle(wb, hoja,
          openxlsx::createStyle(fontColour = cruces_colores[[if (s > 0) "arriba" else "abajo"]]), rows = antes + f, cols = k, stack = TRUE)
      }
    }
    for (i in attr(tab, "cabeceras", exact = TRUE)) {            # encabezados de bloque (tabla de varias variables)
      openxlsx::mergeCells(wb, hoja, cols = seq_len(nc), rows = i + antes)
      openxlsx::addStyle(wb, hoja, tot, rows = i + antes, cols = seq_len(nc), gridExpand = TRUE, stack = TRUE)
    }
    if (nzchar(t$stats)) {                                         # la nota, ajustada al ancho de la tabla
      fila <- nrow(tab) + antes + 2L
      openxlsx::writeData(wb, hoja, t$stats, startRow = fila)
      openxlsx::mergeCells(wb, hoja, cols = seq_len(nc), rows = fila)
      openxlsx::addStyle(wb, hoja, nota, rows = fila, cols = seq_len(nc), gridExpand = TRUE)
      openxlsx::setRowHeights(wb, hoja, fila, heights = 14 * ceiling(nchar(t$stats) / (28 + 14 * (ncol(t$table) - 1))) + 4)
    }
    openxlsx::setColWidths(wb, hoja, seq_len(nc), c(28, rep(14, nc - 1)))
    if (length(marcas_cols)) openxlsx::setColWidths(wb, hoja, marcas_cols, 5)
  }
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
}

export_tables_docx <- function(dir, doc, file) {
  tabs <- doc_tables(dir, doc)
  if (!length(tabs)) stop(t_("Este documento no tiene tablas ni gráficos con tabla."))
  dx <- officer::read_docx()
  seccion <- function(orient) officer::prop_section(page_size = officer::page_size(orient = orient), type = "nextPage")
  orient <- vapply(tabs, function(t) orientacion_word(list(t$table)), "")
  dx <- officer::body_add_par(dx, paste("Tablas ·", doc$title), style = "heading 1")
  for (i in seq_along(tabs)) {
    t <- tabs[[i]]
    if (i > 1 && orient[i] != orient[i - 1]) dx <- officer::body_end_block_section(dx, officer::block_section(seccion(orient[i - 1])))
    dx <- officer::body_add_par(dx, t$title, style = "heading 2")
    if (nzchar(t$subtitle)) dx <- officer::body_add_par(dx, t$subtitle, style = "Normal")
    dx <- tabla_word(dx, t$table, t$palette, orient[i], leyenda = FALSE)      # la nota completa va debajo
    if (nzchar(t$stats)) dx <- officer::body_add_par(dx, t$stats, style = "Normal")
  }
  dx <- officer::body_set_default_section(dx, seccion(orient[length(orient)]))
  quiet_ft(print(dx, target = file))
  invisible(file)
}
