# Reparto de tablas grandes al exportar -------------------------------------------------------
# En el editor una tabla es una caja con barra de desplazamiento; en una presentación o un PDF lo que no
# cabe se pierde. Antes de exportar, paginar_documento() mide cada tabla y, si no cabe en su sitio: reduce
# la letra (sin bajar de `letra_min`), usa el ancho de la página, reparte las filas en páginas de
# continuación y, si ni así cabe a lo ancho, reparte también las columnas. Las tablas que caben no cambian.

letra_min <- 8                        # pt: por debajo no se lee en una diapositiva ni en papel
margen_lado <- 24                     # pt a cada lado de la página
margen_pie <- 34                      # pt: el número de página

# Un trozo de una tabla, con los atributos que describen sus cabeceras y sus marcas.
tabla_parte <- function(tab, filas = seq_len(nrow(tab)), columnas = seq_along(tab)) {
  a <- function(n) attr(tab, n, exact = TRUE)
  out <- tab[filas, columnas, drop = FALSE]
  names(out) <- names(tab)[columnas]                 # nombres repetidos tal cual («Sí» en dos variables)
  rownames(out) <- NULL
  tramos <- function(t) {
    if (is.null(t) || !nrow(t)) return(t)
    do.call(rbind, lapply(seq_len(nrow(t)), function(k) {
      j <- which(columnas >= t$desde[k] & columnas <= t$hasta[k])
      if (length(j)) data.frame(texto = t$texto[k], desde = j[1], hasta = j[length(j)], stringsAsFactors = FALSE)
    }))
  }
  attr(out, "cab_superior") <- tramos(a("cab_superior"))
  attr(out, "cab_control") <- tramos(a("cab_control"))
  if (!is.null(a("cabeceras"))) attr(out, "cabeceras") <- which(filas %in% a("cabeceras"))
  if (!is.null(a("roles"))) attr(out, "roles") <- a("roles")[filas]
  for (n in c("sig_celdas", "inter_celdas")) if (!is.null(a(n))) attr(out, n) <- a(n)[filas, columnas, drop = FALSE]
  for (n in c("sig_texto", "sig_ast", "inter_texto", "cifras")) attr(out, n) <- a(n)
  if (!is.null(a("col_ast"))) attr(out, "col_ast") <- a("col_ast")[columnas]
  if (!is.null(a("col_vars"))) attr(out, "col_vars") <- a("col_vars")[columnas]
  out
}

# Variables que enseña cada elemento de un documento ---------------------------------------------
# Un elemento de un informe puede enseñar solo unas variables de la tabla: las de las filas en una tabla conjunta o en
# un cruce (e$vars) y, en un cruce, las de las columnas (e$cols); siempre por nombre. La tabla lleva en
# attr(, "bloques") la variable de cada encabezado y, los cruces, en attr(, "col_vars") la de cada columna; las
# guardadas antes de tenerlos los toman de su receta.
tabla_con_bloques <- function(obj) {
  tab <- obj$table
  cab <- attr(tab, "cabeceras", exact = TRUE)
  if (length(cab) && is.null(attr(tab, "bloques", exact = TRUE))) {
    for (v in list(obj$spec$vars, obj$spec$filas)) if (length(v) == length(cab)) { attr(tab, "bloques") <- unlist(v); break }
  }
  sup <- attr(tab, "cab_superior", exact = TRUE)
  if (!is.null(sup) && is.null(attr(tab, "col_vars", exact = TRUE))) {
    vars <- unlist(obj$spec$cols %||% obj$spec$columnas)      # las que se guardaban eran las que se veían
    k <- which(nzchar(sup$texto))                             # sus tramos, repetidos en cada categoría de control
    if (length(vars) && length(k) && length(k) %% length(vars) == 0) {
      cv <- character(ncol(tab))
      for (i in seq_along(k)) cv[sup$desde[k[i]]:sup$hasta[k[i]]] <- vars[(i - 1) %% length(vars) + 1]
      attr(tab, "col_vars") <- cv
    }
  }
  tab
}

# La tabla que dibuja un elemento: la del resultado o solo sus variables (en el orden de la tabla). Las filas
# anteriores al primer encabezado (los casos) salen siempre. NULL si ninguna de las elegidas está ya en la tabla.
tabla_elemento <- function(r, e) {
  tab <- tabla_con_bloques(r$object)
  cab <- attr(tab, "cabeceras", exact = TRUE)
  bloques <- attr(tab, "bloques", exact = TRUE)
  if (length(e$vars) && length(bloques)) {
    elegidas <- bloques %in% unlist(e$vars)
    if (!any(elegidas)) return(NULL)
    tab <- tabla_parte(tab, filas = which(c(TRUE, elegidas)[findInterval(seq_len(nrow(tab)), cab) + 1]))
    attr(tab, "bloques") <- bloques[elegidas]
    bloques <- bloques[elegidas]
  }
  cv <- attr(tab, "col_vars", exact = TRUE)
  if (length(e$cols) && length(cv)) {
    columnas <- which(!nzchar(cv) | cv %in% unlist(e$cols))
    if (!any(nzchar(cv[columnas]))) return(NULL)
    tab <- tabla_parte(tab, columnas = columnas)
    attr(tab, "bloques") <- bloques
  }
  trozo <- unlist(e$trozo)
  cab <- attr(tab, "cabeceras", exact = TRUE)
  if (length(trozo) == 2 && length(cab) == 1 && cab < nrow(tab)) {       # una variable en varias páginas
    cuerpo <- seq(cab + 1, nrow(tab))
    n <- ceiling(length(cuerpo) / trozo[2])                              # filas por parte, como en el editor
    filas <- cuerpo[seq_along(cuerpo) > (trozo[1] - 1) * n & seq_along(cuerpo) <= trozo[1] * n]
    if (!length(filas)) return(NULL)
    bloques <- attr(tab, "bloques", exact = TRUE)
    tab <- tabla_parte(tab, filas = c(seq_len(cab), filas))
    attr(tab, "bloques") <- bloques
    if (trozo[1] > 1) tab[cab, 1] <- paste(tab[cab, 1], t_("(cont.)"))
  }
  tab
}

# Título y subtítulo de lo que enseña un elemento: los del resultado o, con menos variables, los suyos.
titulo_elemento <- function(r, tab) {
  sub_ <- r$object$subtitle %||% ""
  n <- length(attr(tab, "cabeceras", exact = TRUE))
  cv <- attr(tab, "col_vars", exact = TRUE)
  if (length(cv)) {                                           # cruce: el título cuenta las variables que lleva
    k <- function(n) paste(n, if (n == 1) "variable" else "variables")
    # el título se guardó en el idioma de quien calculó la tabla, que puede no ser el de quien la mira: se busca en
    # los dos y se deja en el suyo
    titulo <- r$title
    for (l in names(idiomas)) {
      p <- c("Cruce de ", " en filas por ", " en columnas")
      if (l != "es") p <- unname(traducciones(l)[p])
      titulo <- sub(paste0("^", p[1], "\\d+ variables?", p[2], "\\d+ variables?", p[3]),
                    paste0(p[1], k(n), p[2], k(length(unique(cv[nzchar(cv)]))), p[3]), titulo)
    }
    return(list(title = titulo, subtitle = sub_))
  }
  if (!length(attr(tab, "bloques", exact = TRUE)) || n == length(attr(r$object$table, "cabeceras", exact = TRUE))) {
    return(list(title = r$title, subtitle = sub_))
  }
  list(title = if (n == 1) as.character(tab[[1]][attr(tab, "cabeceras", exact = TRUE)]) else t_("Resumen de %s variables", n),
       subtitle = sub("^[^·]*· ", "", sub_))                  # sin el recuento de tipos: queda el de casos
}

# Qué significan las marcas de una tabla, en una frase (NULL si no tiene marcas).
leyenda_marcas <- function(tab) {
  sig <- attr(tab, "sig_celdas", exact = TRUE)
  inter <- attr(tab, "inter_celdas", exact = TRUE)
  if (is.null(sig) && is.null(inter)) return(NULL)
  ast <- isTRUE(attr(tab, "sig_ast", exact = TRUE))
  paste(c(
    if (!is.null(sig)) {
      de <- attr(tab, "sig_texto", exact = TRUE) %||% t_("de la referencia")
      if (ast) paste0(t_("*, ** y ***: la casilla difiere "), de, t_(" (p < 0,05, 0,01 y 0,001); en naranja, por encima; en azul, por debajo."))
      else paste0(t_("En cursiva: la casilla difiere "), de, " (p < 0,05).")
    },
    if (!is.null(inter)) paste0(if (ast) "†, †† y †††" else t_("En cursiva en «Todos»"),
                                t_(": el exceso o defecto no es igual en todas las categorías de «"),
                                attr(tab, "inter_texto", exact = TRUE), "».")), collapse = " ")
}

alto_leyenda <- function(texto, ancho) if (is.null(texto)) 0 else ceiling(nchar(texto) * 4 / max(ancho - 8, 40)) * 10 + 6

n_filas_cabecera <- function(tab) 1L + (!is.null(attr(tab, "cab_superior", exact = TRUE))) + (!is.null(attr(tab, "cab_control", exact = TRUE)))

# Medidas -------------------------------------------------------------------------------------
# Lo que ocupa el texto de cada columna con letra de 10 pt (puntos, sin márgenes de casilla).
texto_columnas <- function(tab) {
  # las marcas en columna aparte ocupan como pegadas a su número: se miden así, con las tres en todas esas columnas
  for (j in columnas_marcadas(tab)) tab[[j]] <- paste0(sin_marcas(tab[[j]]), strrep(marca_ancha(tab), 3))
  for (n in c("sig_celdas", "inter_celdas")) attr(tab, n) <- NULL      # no cambian el texto y componerlas tarda
  ft <- quiet_ft(flextable::autofit(flextable_caring(tab), add_w = 0, add_h = 0))
  pmax(unname(dim(ft)$widths) * 72 - 10, 4)
}

# Márgenes de casilla y altura de una fila de una línea en una tabla repartida o reducida (las mismas en
# PowerPoint y en HTML, para que los dos repartan igual).
medidas <- function(letra) list(lado = 4, arriba = 2, fila = letra * 1.2 + 6)

# Ancho de cada columna con una letra dada. La primera (las etiquetas) se queda con lo que dejen las demás, con un
# mínimo garantizado; si la tabla no cabe por poco, cede ella (parte líneas) antes que dividir la tabla.
anchos_columnas <- function(texto, letra, caja) {
  w <- texto * letra / 10 + 2 * medidas(letra)$lado + 3
  w[1] <- min(w[1], max(130, 0.28 * caja, caja - sum(w[-1])))
  if (sum(w) > caja) w[1] <- max(min(w[1], 9 * letra), w[1] - (sum(w) - caja))
  w
}

# Reparto -------------------------------------------------------------------------------------
# Reparte las filas en páginas. `alto` es el de cada fila; `cabe1` y `cabe`, el sitio para filas en la primera
# página y en las de continuación. Las filas anteriores al primer encabezado (los casos) se repiten en todas;
# el bloque de una variable no se parte salvo que no quepa entero en una página (entonces se repite su
# encabezado), y las filas de la prueba no se separan de la última fila de datos.
repartir_filas <- function(alto, cabeceras = integer(), roles = NULL, cabe1, cabe = cabe1) {
  n <- length(alto)
  cabeceras <- sort(cabeceras[cabeceras >= 1 & cabeceras <= n])
  previas <- if (length(cabeceras) && cabeceras[1] > 1) seq_len(cabeceras[1] - 1) else integer()
  resto <- setdiff(seq_len(n), previas)
  if (!length(resto)) return(list(seq_len(n)))
  pegada <- if (length(roles) == n) roles %in% c("chi", "sig", "v", "desv") else logical(n)
  pegada[cabeceras[cabeceras < n] + 1] <- TRUE                   # un encabezado no se queda solo al pie
  atomo <- cumsum(!pegada)                                       # filas que van siempre juntas
  alto_previas <- sum(alto[previas])
  paginas <- list(); actual <- integer()
  libre <- cabe1 - alto_previas
  nueva <- function() {
    paginas[[length(paginas) + 1]] <<- actual
    actual <<- integer()
    libre <<- cabe - alto_previas
  }
  for (b in unname(split(resto, findInterval(resto, cabeceras)))) {
    h <- sum(alto[b])
    if (h <= libre) { actual <- c(actual, b); libre <- libre - h; next }
    if (length(cabeceras) && h <= cabe - alto_previas) {
      if (length(actual)) nueva()
      actual <- c(actual, b); libre <- libre - h
      next
    }
    cab <- intersect(b, cabeceras)
    if (length(actual) && libre < sum(alto[utils::head(b, 4)])) nueva()      # no empezar un bloque en el último hueco
    for (a in unname(split(b, atomo[b]))) {
      if (sum(alto[a]) > libre && length(actual)) {
        nueva()
        if (length(cab) && !cab %in% a) { actual <- cab; libre <- libre - alto[cab] }
      }
      actual <- c(actual, a); libre <- libre - sum(alto[a])
    }
  }
  if (length(actual)) paginas[[length(paginas) + 1]] <- actual
  lapply(paginas, function(p) c(previas, p))
}

# Reparte las columnas en partes que quepan en `cabe`. No se separan las columnas de una variable (o de una
# categoría de control) salvo que no quepan solas; las etiquetas y los totales sueltos se repiten en todas.
repartir_columnas <- function(tab, anchos, cabe) {
  ctl <- attr(tab, "cab_control", exact = TRUE)
  sup <- attr(tab, "cab_superior", exact = TRUE)
  fijas <- 1L
  tramos <- function(t) Map(seq, t$desde, t$hasta)
  unidades <- if (!is.null(ctl)) tramos(ctl)
  else if (!is.null(sup)) {
    sueltas <- !nzchar(sup$texto)
    fijas <- c(1L, unlist(tramos(sup[sueltas, ])))
    tramos(sup[!sueltas, ])
  } else as.list(seq_along(tab)[-1])
  libre <- cabe - sum(anchos[fijas])
  unidades <- unlist(lapply(unidades, function(u) {
    if (sum(anchos[u]) <= libre || length(u) == 1) return(list(u))
    g <- integer(length(u)); s <- 0; k <- 1L
    for (i in seq_along(u)) {
      if (s + anchos[u[i]] > libre && s > 0) { k <- k + 1L; s <- 0 }
      s <- s + anchos[u[i]]; g[i] <- k
    }
    unname(split(u, g))
  }), recursive = FALSE)
  partes <- list(); actual <- integer()
  for (u in unidades) {
    if (length(actual) && sum(anchos[c(actual, u)]) > libre) { partes[[length(partes) + 1]] <- actual; actual <- integer() }
    actual <- c(actual, u)
  }
  if (length(actual)) partes[[length(partes) + 1]] <- actual
  lapply(partes, function(p) sort(unique(as.integer(c(fijas, p)))))
}

# Cómo se coloca una tabla en una caja de `caja` puntos de ancho, con `alto1` libres en su página y `alto` en
# las de continuación; `ancho_max` es el ancho útil de la página. Devuelve list(ancho, partes): cada parte, lo
# que dibuja una página (sin `letra`, la tabla entera tal como se dibujaba).
plan_tabla <- function(tab, motor, caja, alto1, alto, ancho_max, pal = NULL, texto = texto_columnas(tab)) {
  ley <- leyenda_marcas(tab)
  # filas de cabecera, contando las líneas de más de los nombres con saltos (tablas de Analizar)
  nh <- n_filas_cabecera(tab) + max(0, lengths(strsplit(as.character(names(tab)), "\n", fixed = TRUE)) - 1)
  # 1. tal como está, si se lee y cabe
  if (motor == "pptx") {
    ft <- encajar_flextable(flextable_caring(tab, pal), tab, caja / 72)
    letra <- ft$body$styles$text$font.size$data[1, 1]
    d <- flextable::flextable_dim(ft)
    h <- d$heights * 72
    if (letra >= letra_min && d$widths * 72 <= caja + 1 && h + alto_leyenda(ley, caja) <= alto1) {
      return(list(ancho = caja, partes = list(list(alto = h + alto_leyenda(ley, caja), alto_tabla = h))))
    }
  } else {
    h <- (nrow(tab) + nh) * 23.4 + 2                             # letra de 12 px y márgenes de 4 × 8
    if (sum(texto * 1.2 + 16) <= caja && h + alto_leyenda(ley, caja) <= alto1) {
      return(list(ancho = caja, partes = list(list(alto = h + alto_leyenda(ley, caja)))))
    }
  }
  # 2. la letra más grande que quepa a lo ancho: primero en su caja y, si no, en toda la página
  ancho <- NULL
  for (w in unique(c(caja, max(caja, ancho_max)))) {
    for (letra in seq(10, letra_min)) {
      if (sum(anchos_columnas(texto, letra, w)) <= w + 0.5) { ancho <- w; break }
    }
    if (!is.null(ancho)) break
  }
  if (is.null(ancho)) {                                          # ni así: por columnas
    ancho <- max(caja, ancho_max); letra <- letra_min
    cols <- repartir_columnas(tab, anchos_columnas(texto, letra, ancho), ancho)
  } else cols <- list(seq_along(tab))
  m <- medidas(letra)
  anchos <- anchos_columnas(texto, letra, ancho)
  # 3. las filas, en las páginas que hagan falta
  lineas <- pmax(1, ceiling(nchar(as.character(tab[[1]])) * letra * 0.5 / max(anchos[1] - 2 * m$lado, 20)))
  cabeceras <- attr(tab, "cabeceras", exact = TRUE)
  lineas[cabeceras] <- 1                                         # el nombre de la variable ocupa todo el ancho
  alto_filas <- m$fila + (lineas - 1) * letra * 1.2                # los márgenes, una vez por fila
  extra <- nh * m$fila + alto_leyenda(ley, ancho) + 4
  partes <- list()
  for (j in seq_along(cols)) {
    primera <- if (j == 1) alto1 else alto
    paginas <- repartir_filas(alto_filas, cabeceras, attr(tab, "roles", exact = TRUE), primera - extra, alto - extra)
    for (filas in paginas) {
      partes[[length(partes) + 1]] <- list(filas = filas, columnas = cols[[j]], letra = letra, anchos = anchos[cols[[j]]],
                                          alto_tabla = sum(alto_filas[filas]) + nh * m$fila,
                                          alto = sum(alto_filas[filas]) + extra)
    }
  }
  # un bloque partido entre dos páginas repite su encabezado diciendo que sigue
  for (i in seq_along(partes)[-1]) {
    if (!identical(partes[[i]]$columnas, partes[[i - 1]]$columnas)) next
    sigue <- intersect(partes[[i]]$filas, intersect(cabeceras, unlist(lapply(partes[seq_len(i - 1)], `[[`, "filas"))))
    partes[[i]]$sigue <- match(sigue, partes[[i]]$filas)
  }
  list(ancho = max(vapply(partes, function(p) sum(p$anchos), 0)), partes = partes)
}

# El trozo de tabla que dibuja una parte.
tabla_de_parte <- function(tab, parte) {
  if (is.null(parte$letra)) return(tab)
  out <- tabla_parte(tab, parte$filas, parte$columnas)
  for (i in parte$sigue) out[i, 1] <- paste(out[i, 1], t_("(cont.)"))
  out
}

# La marca más ancha que puede salir en una tabla, y lo que ocupan tres de ellas con una letra dada (puntos)
marca_ancha <- function(tab) if (is.null(attr(tab, "inter_celdas", exact = TRUE))) "*" else "†"
ancho_marcas <- function(tab, letra) letra * if (marca_ancha(tab) == "*") 1.3 else 1.8

# Los anchos (puntos) de las columnas de la flextable a partir de los de la tabla: cada columna con marcas son dos, el
# número y, a su lado, las marcas. `lado`: el margen de casilla.
anchos_partidos <- function(tab, anchos, letra, lado) {
  marc <- columnas_marcadas(tab)
  marca <- ancho_marcas(tab, letra) + lado
  unlist(lapply(seq_along(anchos), function(j) if (j %in% marc) c(anchos[j] - marca, marca) else anchos[j]))
}

# Reduce la letra hasta que la tabla quepa en `ancho` (pulgadas). flextable::fit_to_width vuelve a autoajustar y no cuenta
# los títulos combinados: con columnas partidas, los anchos se ponen aquí, a partir de los de la tabla sin partir.
encajar_flextable <- function(ft, tab, ancho) {
  if (!length(columnas_marcadas(tab))) return(quiet_ft(flextable::fit_to_width(ft, max_width = ancho)))
  if (sum(dim(ft)$widths) <= ancho) return(ft)
  texto <- texto_columnas(tab)
  for (letra in 9:4) {
    ft <- quiet_ft(flextable::autofit(flextable::fontsize(ft, size = letra, part = "all"), add_w = 0, add_h = 0))
    w <- anchos_partidos(tab, texto * letra / 10 + 10, letra, 5) / 72
    ft <- flextable::width(ft, j = seq_along(w), width = w)
    if (sum(w) <= ancho) break
  }
  ft
}

# La flextable de una parte, con su letra, sus márgenes y sus anchos. `tab`: el trozo de tabla que dibuja.
ajustar_flextable <- function(ft, parte, tab) {
  m <- medidas(parte$letra)
  # cada columna con marcas son dos en la flextable: su ancho se reparte entre el número y las marcas
  marc <- columnas_marcadas(tab)
  anchos <- anchos_partidos(tab, parte$anchos, parte$letra, m$lado)
  cols_marcas <- which(duplicated(rep(seq_along(parte$anchos), 1L + seq_along(parte$anchos) %in% marc)))
  quiet_ft({
    ft <- flextable::fontsize(ft, size = parte$letra, part = "all")
    ft <- flextable::padding(ft, padding.top = m$arriba, padding.bottom = m$arriba,
                             padding.left = m$lado, padding.right = m$lado, part = "all")
    if (length(cols_marcas)) {                                    # sin hueco entre el número y sus marcas
      ft <- flextable::padding(ft, j = cols_marcas - 1L, padding.right = 0, part = "body")
      ft <- flextable::padding(ft, j = cols_marcas, padding.left = 0, part = "body")
    }
    ft <- flextable::width(ft, j = seq_along(anchos), width = anchos / 72)
    ft <- flextable::height_all(ft, height = m$fila / 72, part = "all")
    flextable::hrule(ft, rule = "atleast", part = "all")
  })
}

# El documento con las tablas repartidas: añade las páginas de continuación y anota en cada elemento de
# tabla qué parte dibuja (`parte`). Solo para exportar: lo que se guarda no cambia.
paginar_documento <- function(dir, doc, motor) {
  sz <- page_size(doc$type)
  salida <- list()
  anchos <- new.env(parent = emptyenv())      # medir una tabla tarda: una vez por resultado
  medir <- function(id, tab) {
    if (is.null(anchos[[id]])) anchos[[id]] <- texto_columnas(tab)
    anchos[[id]]
  }
  for (p in doc$pages) {
    els <- p$elements
    extra <- list()
    decorado <- Filter(function(e) identical(e$kind, "shape") && isTRUE(e$role %in% decor_roles), els)
    titulo <- Filter(function(e) identical(e$kind, "text") && isTRUE(e$role %in% c("title", "heading")), els)
    titulo <- if (length(titulo)) titulo[[1]]
    # en las de continuación, la tabla empieza debajo del título y del decorado de la cabecera (bandas, rayas)
    cabecera <- Filter(function(e) e$y < sz[["h"]] / 4 && e$h < sz[["h"]] / 4, decorado)
    arriba <- max(c(margen_lado, if (!is.null(titulo)) titulo$y + titulo$h, vapply(cabecera, function(e) e$y + e$h, 0))) + 8
    for (k in seq_along(els)) {
      e <- els[[k]]
      if (!identical(e$kind, "result")) next
      r <- load_result(dir, e$ref %||% "")
      if (is.null(r) || !identical(r$kind, "tabla") || is.null(r$object$table) || !nrow(r$object$table)) next
      tab <- tabla_elemento(r, e)
      if (is.null(tab)) next
      marco <- if (!is.null(v_color(e$style$bg))) 8 else 0           # la tarjeta de fondo deja 8 pt alrededor
      # sitio libre: hasta el pie o hasta el primer elemento que haya debajo (y, por arriba, el último que haya encima)
      vecinos <- Filter(function(o) !isTRUE(o$role %in% decor_roles) && o$x < e$x + e$w && o$x + o$w > e$x, els[-k])
      suelo <- min(c(sz[["h"]] - margen_pie, vapply(Filter(function(o) o$y > e$y + 20, vecinos), function(o) o$y - 6, 0)))
      techo <- max(c(margen_lado + 8, vapply(Filter(function(o) o$y < e$y, vecinos), function(o) o$y + o$h + 6, 0)))
      alto <- sz[["h"]] - margen_pie - arriba
      planificar <- function(y) {
        alto1 <- max(suelo - y, min(e$h, sz[["h"]] - y - margen_lado))
        plan_tabla(tab, motor, e$w - 2 * marco, alto1 - 2 * marco, alto - 2 * marco,
                   sz[["w"]] - 2 * margen_lado - 2 * marco, v_choice(e$style$palette, names(chart_palettes)),
                   texto = medir(paste(c(e$ref, unlist(e$vars), "|", unlist(e$cols), "|", unlist(e$trozo)), collapse = "\r"), tab))   # solo se mide si hace falta (perezoso)
      }
      y1 <- e$y
      plan <- planificar(y1)
      if (length(plan$partes) > 1 && techo < e$y - 1) {          # antes de partirla, ocupar el hueco de encima
        subida <- planificar(techo)
        if (length(subida$partes) < length(plan$partes)) { plan <- subida; y1 <- techo }
      }
      colocar <- function(parte, y) {
        x <- e
        x$parte <- parte
        x$y <- y
        if (plan$ancho + 2 * marco > e$w + 1) {                  # más ancha que su caja: sin salirse por la derecha
          x$w <- plan$ancho + 2 * marco
          x$x <- max(0, min(e$x, sz[["w"]] - margen_lado - x$w))
        }
        x$h <- if (is.null(parte$letra)) max(e$h, parte$alto + 2 * marco) else parte$alto + 2 * marco
        x
      }
      els[[k]] <- colocar(plan$partes[[1]], y1)
      for (parte in plan$partes[-1]) {
        t2 <- titulo
        if (!is.null(t2)) {
          t2$text <- paste(t2$text %||% "", t_("(cont.)"))
          if (length(t2$runs)) t2$runs <- c(t2$runs, list(list(t = t_(" (cont.)"))))
        }
        extra[[length(extra) + 1]] <- list(id = p$id, kind = p$kind, bg = p$bg,
                                           elements = compact(c(decorado, list(t2), list(colocar(parte, arriba)))))
      }
    }
    p$elements <- els
    salida <- c(salida, list(p), extra)
  }
  doc$pages <- salida
  doc
}

# Word ----------------------------------------------------------------------------------------
# Ancho útil de una página A4, en puntos. El texto fluye de una página a otra, así que aquí no se reparten
# filas: se apaisa la página, se reparten las columnas si ni así caben y se evita partir el bloque de una variable.
ancho_word <- c(portrait = 6.3 * 72, landscape = 9.7 * 72)

anchos_minimos_word <- function(tab) texto_columnas(tab) * letra_min / 10 + 13

# Apaisada si alguna de las tablas no cabe en vertical ni con la letra mínima.
orientacion_word <- function(tablas) {
  no_cabe <- vapply(tablas, function(t) sum(anchos_minimos_word(t)) > ancho_word[["portrait"]], TRUE)
  if (any(no_cabe)) "landscape" else "portrait"
}

tabla_word <- function(dx, tab, pal, orient, leyenda = TRUE) {
  ancho <- ancho_word[[orient]]
  anchos <- anchos_minimos_word(tab)
  cols <- if (sum(anchos) > ancho) repartir_columnas(tab, anchos, ancho) else list(seq_along(tab))
  ley <- if (leyenda) leyenda_marcas(tab)
  for (k in seq_along(cols)) {
    parte <- if (length(cols) > 1) tabla_parte(tab, columnas = cols[[k]]) else tab
    ft <- encajar_flextable(flextable_caring(parte, pal), parte, ancho / 72)
    if (orient == "landscape" || nrow(parte) > 20) {    # tablas grandes: filas compactas
      ft <- flextable::padding(ft, padding.top = 2, padding.bottom = 2, part = "all")
      ft <- flextable::height_all(ft, height = medidas(8)$fila / 72, part = "all")
      ft <- flextable::hrule(ft, rule = "atleast", part = "all")
    }
    cab <- attr(parte, "cabeceras", exact = TRUE)
    if (length(cab)) {                                  # cada bloque junto, y su nombre nunca solo al pie
      juntas <- setdiff(seq_len(nrow(parte) - 1), cab[-1] - 1)
      if (!is.null(ley) && k == length(cols)) juntas <- c(juntas, nrow(parte))
      ft <- flextable::keep_with_next(ft, i = juntas, part = "body")
    }
    if (k > 1) dx <- officer::body_add_par(dx, "", style = "Normal")
    dx <- quiet_ft(flextable::body_add_flextable(dx, ft))
  }
  if (!is.null(ley)) {
    dx <- officer::body_add_fpar(dx, officer::fpar(officer::ftext(ley,
            officer::fp_text(font.size = 8, color = "#555555", font.family = "Arial"))))
  }
  dx
}

# Excel ---------------------------------------------------------------------------------------
# La cabecera de una tabla amplia (variable de control, variables de columna y categorías) en varias filas, con
# las celdas combinadas como en pantalla. Devuelve las filas que ocupa (0 si la tabla no es de este tipo).
cabecera_xlsx <- function(wb, hoja, tab, estilo, fila = 4) {
  sup <- attr(tab, "cab_superior", exact = TRUE)
  ctl <- attr(tab, "cab_control", exact = TRUE)
  if (is.null(sup) || !nrow(sup)) return(0L)
  nh <- n_filas_cabecera(tab)
  texto <- matrix("", nh, ncol(tab))
  unir <- list()
  casilla <- function(filas, cols, valor) {
    texto[filas[1], cols[1]] <<- valor
    if (length(filas) > 1 || length(cols) > 1) unir[[length(unir) + 1]] <<- list(filas = filas, cols = cols)
  }
  casilla(seq_len(nh), 1L, names(tab)[1])
  for (k in seq_len(NROW(ctl))) casilla(1L, ctl$desde[k]:ctl$hasta[k], ctl$texto[k])
  for (k in seq_len(nrow(sup))) {
    j <- sup$desde[k]:sup$hasta[k]
    if (nzchar(sup$texto[k])) {
      casilla(nh - 1L, j, sup$texto[k])
      texto[nh, j] <- names(tab)[j]
    } else for (i in j) casilla((nh - 1L):nh, i, names(tab)[i])
  }
  openxlsx::writeData(wb, hoja, as.data.frame(texto), startRow = fila, colNames = FALSE)
  openxlsx::addStyle(wb, hoja, estilo, rows = fila + seq_len(nh) - 1L, cols = seq_len(ncol(tab)), gridExpand = TRUE)
  for (u in unir) openxlsx::mergeCells(wb, hoja, cols = u$cols, rows = fila + u$filas - 1L)
  nh
}
