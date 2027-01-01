# Tablas de la nube de puntos (surScat) ------------------------------------------------------
# Contribuciones de las variables a los dos ejes representados, perfil de los grupos y, a elección,
# varianza explicada, rasgos de cada grupo, coordenadas de las categorías y cruce de agrupaciones.
# Todo sale de la red ya construida (net$nodes, net$clusters y scatTables()).

# Tablas que solo se ven si se marcan en «Tablas adicionales»
scat_extras <- c(scat_categorias = "Coordenadas de las categorías", scat_rasgos = "Rasgos de cada grupo",
                 scat_cruce = "Cruce de agrupaciones")

# Las dos vistas: las tablas de los factores y las de los grupos
scat_vistas <- c("Factorial: varianza y contribuciones" = "factorial", "Grupos (conglomerados)" = "grupos")
scat_de_grupos <- c("scat_perfil", "scat_rasgos", "scat_cruce")

# Nombre corto de un grupo («Hclust: 2» → «Grupo 2»)
scat_grupo_corto <- function(x) {
  x <- sub(paste0("^(Grupo|Group|Pam|Hclust|Kmeans|", paste(comunidad_metodos, collapse = "|"), "): *"), "Grupo ", x, ignore.case = TRUE)
  x[grepl("^Grupo (resto|rest|resta)$", x)] <- t_("Resto")
  x
}

# Las soluciones factoriales de la red (la principal y las rotaciones): nombre del plano en netCoin,
# columnas de las saturaciones que corresponden a sus dos ejes y rotación (NULL en la principal).
# Los planos sin factores (t-SNE, MDS…) y los ajustados por Procrustes no entran.
scat_soluciones <- function(net, spec) {
  l <- attr(net, "loadings")
  if (is.null(l)) return(list())
  f <- c(scat_eje(spec$xaxis, 1L)$factor, scat_eje(spec$yaxis, 2L)$factor)
  pref <- if (l$type == "pca") "PC" else "F"
  ejes <- ifelse(is.na(f), NA_character_, paste0(pref, f))        # NA: en ese eje va una variable
  planos <- names(net$layouts)
  # sin planos añadidos, netCoin nombra el principal con los rótulos de los ejes, sin el paréntesis
  principal <- if (length(planos)) planos[1] else attr(net, "planeName") %||%
    paste(sub(" *\\([^()]*\\) *$", "", as.character(net$options$axesLabels)[1:2]), collapse = "-")
  nombre <- switch(l$type, pca = t_("Componentes principales"), famd = t_("Análisis de datos mixtos"),
                   t_("Correspondencias múltiples"))
  if (!all(is.na(ejes))) nombre <- paste0(nombre, " (", paste(ejes[!is.na(ejes)], collapse = t_(" y ")), ")")
  out <- list(list(plano = principal, rot = NULL, ejes = ejes, nombre = nombre))
  for (p in planos[-1]) {
    m <- regmatches(p, regexec("^(varimax|quartimax|equamax)( ([0-9]+)-([0-9]+))?$", p))[[1]]
    if (!length(m)) next
    ij <- if (nzchar(m[4])) as.integer(m[4:5]) else 1:2
    out <- c(out, list(list(plano = p, rot = m[2], ejes = paste0("RC", ij),
      nombre = paste0(names(axes_rotations)[match(m[2], axes_rotations)], " (RC", ij[1], " y RC", ij[2], ")"))))
  }
  stats::setNames(out, vapply(out, `[[`, "", "plano"))
}

scat_solucion <- function(net, spec, clave = NULL) {
  s <- scat_soluciones(net, spec)
  if (!length(s)) return(NULL)
  if (length(clave) == 1 && clave %in% names(s)) s[[clave]] else s[[1]]
}

# Las agrupaciones de la red (columnas de grupos de net$nodes), con su nombre en español.
# La solución principal (la última de k-medias sobre los factores) va primero.
scat_agrupaciones <- function(net) {
  cols <- intersect(attr(net, "clusterColumns"), names(net$nodes))
  if (!length(cols)) return(character())
  base <- sub("\\(.*$", "", cols)
  k <- sub("^0+", "", sub("^.*\\((.*)\\)$", "\\1", cols))
  metodo <- c(Grupos = t_("K-medias sobre los factores"), Groups = t_("K-medias sobre los factores"),
              kmeans = t_("K-medias sobre las variables"), pam = t_("PAM (k-medoides)"), hclust = t_("Jerárquico"),
              LCA = t_("Clases latentes"), LPA = t_("Perfiles latentes"),
              stats::setNames(paste0(t_("Comunidades"), " (", t_(names(comunidad_metodos)), ")"), comunidad_metodos))
  nom <- ifelse(base %in% names(metodo), metodo[base], base)
  principal <- base %in% c("Grupos", "Groups")
  o <- c(rev(which(principal)), which(!principal))
  stats::setNames(cols[o], paste0(nom, " · ", k, t_(" grupos"))[o])
}

scat_agrupacion <- function(net, clave = NULL) {
  a <- scat_agrupaciones(net)
  if (!length(a)) return(NULL)
  if (length(clave) == 1 && clave %in% a) clave else a[[1]]
}

scat_agrupacion_nombre <- function(net, col) { a <- scat_agrupaciones(net); names(a)[match(col, a)] }

# Casos dibujados, con su peso, y las variables del análisis (activas y pasivas)
scat_casos <- function(net, spec) {
  nd <- net$nodes
  w <- attr(net, "nodeWeight")
  casos <- rep(1, nrow(nd))                                        # casos que hay en cada punto
  nc <- attr(net, "nodoCaso")
  if (!is.null(nc)) {                                              # con los casos iguales juntos, varios
    casos <- tabulate(nc, nrow(nd))
    if (is.null(w) && !is.null(attr(net, "caseWeight"))) w <- as.vector(rowsum(attr(net, "caseWeight"), nc))
  }
  act <- intersect(spec$vars, names(nd))
  list(nd = nd, w = as.numeric(w %||% casos), casos = casos, activas = act,
       vars = c(act, setdiff(intersect(scat_pasivas(spec), names(nd)), act)))
}

wmedia <- function(x, w) sum(x * w) / sum(w)

# Aviso común: si se dibuja una muestra, las cifras de los casos salen de ella
scat_muestra_nota <- function(d, spec, net) {
  total <- attr(net, "sampledFrom")
  w <- spec$weight %||% ""
  paste(c(if (nzchar(w) && w %in% names(d)) paste0(t_("Cifras ponderadas por «"), var_label(d, w), "»."),
          if (!is.null(total)) paste0(t_("Calculado con la muestra de "), fmt_int(nrow(net$nodes)), t_(" de los "),
            fmt_int(total), if (is.null(attr(net, "nodoCaso"))) t_(" casos que se dibuja; sube el «Máximo de puntos» para usarlos todos.")
              else t_(" puntos que se dibuja; sube el «Máximo de puntos» para usarlos todos."))), collapse = " ")
}

# Tabla de texto para informes a partir de la descripción de columnas (id, name, tipo, fmt)
scat_df <- function(t, tipos = NULL) {
  if (is.null(t)) return(NULL)
  usar <- Filter(function(c) !nzchar(c$tipo %||% "") || is.null(tipos) || c$tipo %in% tipos, t$cols)
  df <- as.data.frame(lapply(usar, function(c) {
    x <- t$tab[[c$id]]
    if (is.null(c$fmt)) as.character(x) else ifelse(is.na(x), "", c$fmt(x))
  }), stringsAsFactors = FALSE, optional = TRUE)
  names(df) <- vapply(usar, `[[`, "", "name")
  df
}

scat_reactable <- function(t, tipos, ocultas) {
  if (is.null(t)) return(NULL)
  defs <- lapply(t$cols, function(c) {
    f <- c$fmt
    list(id = c$id, name = c$name, tipo = c$tipo, minWidth = c$minWidth %||% 90, align = if (is.null(f)) "left" else "right",
         cell = if (!is.null(f)) function(v, i) if (is.na(v)) "" else f(v))
  })
  tabla_medidas(t$tab, defs, tipos, ocultas)
}

col_txt <- function(id, name, minWidth = 160) list(id = id, name = name, minWidth = minWidth)
col_num <- function(id, name, tipo = "", digits = 2, minWidth = 90) {
  force(digits)
  list(id = id, name = name, tipo = tipo, minWidth = minWidth, fmt = function(v) fmt_num(v, digits))
}

# Contribuciones -----------------------------------------------------------------------------
# Por cada eje: la saturación (componentes principales) o la medida de discriminación η²
# (correspondencias y datos mixtos; en estos, r² en las numéricas) y la contribución, el % del eje que se debe a cada variable activa
# (su cuadrado de saturación, o su η², sobre la suma de los de todas las activas).
scat_contrib_tipos <- c(medida = "Saturación o discriminación (η²)", contrib = "Contribución (%)", h2 = "Comunalidad")

scat_contrib <- function(d, net, spec, sol = NULL) {
  s <- scat_solucion(net, spec, sol)
  l <- attr(net, "loadings")
  if (is.null(s)) return(NULL)
  m <- if (is.null(s$rot)) l$table else l$rotated[[s$rot]]
  cuales <- which(!is.na(s$ejes))
  if (is.null(m) || !length(cuales) || !all(s$ejes[cuales] %in% names(m))) return(NULL)
  m <- m[m$role == "active", , drop = FALSE]
  pca <- l$type == "pca"
  tab <- data.frame(c1 = vapply(m$variable, function(v) var_label(d, v), ""), stringsAsFactors = FALSE)
  cols <- list(col_txt("c1", "Variable", 220))
  for (j in cuales) {
    e <- s$ejes[j]
    cuad <- if (pca) m[[e]]^2 else m[[e]]
    tab[[paste0("m", j)]] <- m[[e]]
    tab[[paste0("p", j)]] <- 100 * cuad / sum(cuad)
    cols <- c(cols, list(col_num(paste0("m", j), paste(if (pca) t_("Saturación") else "η²", e), "medida", 3),
                         col_num(paste0("p", j), paste(t_("Contrib. %"), e), "contrib", 1, 110)))
  }
  # La comunalidad suma todos los factores extraídos (no solo los dos representados)
  if (pca && "h2" %in% names(m)) { tab$h2 <- m$h2; cols <- c(cols, list(col_num("h2", t_("Comunalidad"), "h2", 3, 110))) }
  list(tab = tab, cols = cols)
}

# Varianza explicada -------------------------------------------------------------------------
scat_varianza_tipos <- c(valor = "Autovalor", pct = "Porcentaje", acum = "% acumulado")

scat_varianza <- function(net, spec, sol = NULL) {
  s <- scat_solucion(net, spec, sol)
  if (is.null(s)) return(NULL)
  l <- attr(net, "loadings")
  v <- l$variance
  if (!is.null(s$rot)) v <- v[v$solution == s$rot, , drop = FALSE]
  ejes <- s$ejes[!is.na(s$ejes)]
  if (!length(ejes)) return(NULL)
  v <- v[match(ejes, v$factor), , drop = FALSE]
  tab <- data.frame(c1 = ejes, c2 = v$eigenvalue, c3 = v$percent, c4 = cumsum(v$percent), stringsAsFactors = FALSE)
  cols <- list(col_txt("c1", t_("Eje"), 100), col_num("c2", t_("Autovalor"), "valor", 3),
    col_num("c3", if (l$type == "pca") t_("% de varianza") else t_("% de inercia"), "pct", 1, 120),
    col_num("c4", t_("% de los dos ejes"), "acum", 1, 140))
  if (length(ejes) < 2) cols <- cols[-4]                           # el otro eje es una variable
  list(tab = tab, cols = cols)
}

# Perfil de los grupos -----------------------------------------------------------------------
# Una fila por eje representado, por variable numérica (medias) y por categoría de las cualitativas
# (% dentro de la columna). La cabecera de cada grupo lleva su tamaño.
scat_perfil_tipos <- c(total = "Total", grupos = "Grupos")

scat_perfil <- function(d, net, spec, sol = NULL, grupo = NULL) {
  g <- scat_agrupacion(net, grupo)
  s <- scat_solucion(net, spec, sol)
  if (is.null(g) || is.null(s)) return(NULL)
  cs <- scat_casos(net, spec)
  gr <- droplevels(factor(cs$nd[[g]]))
  niveles <- levels(gr)
  idx <- c(list(seq_along(gr)), lapply(niveles, function(n) which(gr == n)))
  por_columna <- function(f) vapply(idx, f, 0)
  filas <- list()
  fila <- function(variable, valor, medida, x) filas[[length(filas) + 1]] <<- list(variable, valor, medida, x)
  # Medias en los ejes: los centroides de netCoin; el total, la media de los centroides según su peso
  m <- net$clusters[[paste0(g, ".", s$plano)]]
  if (!is.null(m)) {
    peso <- por_columna(function(i) sum(cs$w[i]))[-1]
    m <- m[niveles, , drop = FALSE]
    for (j in which(!is.na(s$ejes))) fila(paste(t_("Eje"), s$ejes[j]), "", "Media", c(wmedia(m[, j], peso), m[, j]))
  }
  for (v in cs$vars) {
    x <- cs$nd[[v]]
    lab <- var_label(d, v)
    if (is.numeric(x)) {
      fila(lab, "", t_("Media"), por_columna(function(i) wmedia(x[i], cs$w[i])))
    } else {
      x <- droplevels(factor(x))
      for (cat in levels(x)) fila(lab, cat, "%", por_columna(function(i) 100 * wmedia(x[i] == cat, cs$w[i])))
    }
  }
  tab <- data.frame(c1 = vapply(filas, `[[`, "", 1), c2 = vapply(filas, `[[`, "", 2), c3 = vapply(filas, `[[`, "", 3),
                    stringsAsFactors = FALSE)
  val <- do.call(rbind, lapply(filas, `[[`, 4))
  val[abs(val) < 0.005] <- 0    # para no escribir «-0,00»
  n <- por_columna(function(i) sum(cs$w[i]))
  # cabecera en tres líneas: nombre, frecuencia y porcentaje
  cab <- paste0(c("Total", scat_grupo_corto(niveles)), "\nn = ", fmt_int(round(n)), "\n", fmt_num(100 * n / n[1], 1), "%")
  cols <- list(col_txt("c1", "Variable", 200), col_txt("c2", t_("Categoría"), 120), col_txt("c3", t_("Medida"), 70))
  for (k in seq_along(cab)) {
    id <- paste0("g", k)
    tab[[id]] <- val[, k]
    cols <- c(cols, list(col_num(id, cab[k], if (k == 1) "total" else "grupos", 2, 90)))
  }
  list(tab = tab, cols = cols)
}

# Rasgos de cada grupo -----------------------------------------------------------------------
# Categorías y medias que se apartan del total (p < 0,05), con el valor test de Lebart: la
# diferencia dividida por su error al sacar al azar del total un grupo de ese tamaño.
scat_rasgos_tipos <- c(grupo = "En el grupo", total = "En el total", dif = "Diferencia", v = "Valor test", p = "p")

scat_rasgos <- function(d, net, spec, grupo = NULL) {
  g <- scat_agrupacion(net, grupo)
  if (is.null(g)) return(NULL)
  cs <- scat_casos(net, spec)
  gr <- droplevels(factor(cs$nd[[g]]))
  N <- sum(cs$casos)
  filas <- list()
  fila <- function(grupo, variable, valor, en, tot, error) {
    if (!is.finite(error) || error <= 0) return()
    v <- (en - tot) / error
    filas[[length(filas) + 1]] <<- data.frame(c1 = grupo, c2 = variable, c3 = valor, c4 = en, c5 = tot,
      c6 = en - tot, c7 = v, c8 = 2 * stats::pnorm(-abs(v)), stringsAsFactors = FALSE)
  }
  for (n in levels(gr)) {
    i <- which(gr == n); ng <- sum(cs$casos[i])
    corr <- (N - ng) / (N - 1) / ng
    nombre <- scat_grupo_corto(n)
    for (v in cs$vars) {
      x <- cs$nd[[v]]
      if (is.numeric(x)) {
        tot <- wmedia(x, cs$w)
        fila(nombre, var_label(d, v), t_("(media)"), wmedia(x[i], cs$w[i]), tot, sqrt(wmedia((x - tot)^2, cs$w) * corr))
      } else {
        x <- droplevels(factor(x))
        for (cat in levels(x)) {
          p <- wmedia(x == cat, cs$w)
          fila(nombre, var_label(d, v), cat, 100 * wmedia(x[i] == cat, cs$w[i]), 100 * p, 100 * sqrt(p * (1 - p) * corr))
        }
      }
    }
  }
  if (!length(filas)) return(NULL)
  tab <- do.call(rbind, filas)
  tab <- tab[tab$c8 < 0.05, , drop = FALSE]
  if (!nrow(tab)) return(NULL)
  tab <- tab[order(tab$c1, -tab$c7), , drop = FALSE]
  rownames(tab) <- NULL
  list(tab = tab, cols = list(col_txt("c1", t_("Grupo"), 90), col_txt("c2", "Variable", 200), col_txt("c3", t_("Categoría"), 120),
    col_num("c4", t_("En el grupo (% o media)"), "grupo", 2, 120), col_num("c5", t_("En el total"), "total", 2, 100),
    col_num("c6", t_("Diferencia"), "dif", 2), col_num("c7", t_("Valor test"), "v", 2),
    list(id = "c8", name = "p", tipo = "p", minWidth = 80, fmt = function(v) fmt_p_tabla(v))))
}

# Qué parte de la variación de `y` recoge el plano (0 a 1): es el «ajuste» del biplot
ajuste_plano <- function(y, x1, x2, w) {
  total <- sum(w * (y - wmedia(y, w))^2)
  if (!is.finite(total) || total <= 0) return(NA_real_)
  max(0, 1 - sum(w * stats::lm.wfit(cbind(1, x1, x2), y, w)$residuals^2) / total)
}

# Coordenadas de las categorías (correspondencias y datos mixtos) ----------------------------
# Cada categoría, en el punto medio (ponderado) de los casos dibujados que la tienen
scat_categorias_tipos <- c(n = "Casos (n)", coord = "Coordenadas", papel = "Activa o pasiva")

scat_categorias <- function(d, net, spec) {
  if (!isTRUE(attr(net, "loadings")$type %in% c("mca", "famd"))) return(NULL)
  cs <- scat_casos(net, spec)
  s <- scat_solucion(net, spec)
  if (!all(c("fx", "fy") %in% names(cs$nd))) return(NULL)
  tab <- do.call(rbind, lapply(cs$vars, function(v) {
    x <- cs$nd[[v]]
    if (is.numeric(x)) return(NULL)
    x <- droplevels(factor(x))
    do.call(rbind, lapply(levels(x), function(cat) {
      i <- which(x == cat)
      data.frame(c1 = var_label(d, v), c2 = cat, c3 = if (v %in% cs$activas) t_("Activa") else t_("Pasiva"),
                 c4 = round(sum(cs$w[i])), c5 = wmedia(cs$nd$fx[i], cs$w[i]), c6 = wmedia(cs$nd$fy[i], cs$w[i]),
 c7 = ajuste_plano(as.numeric(!is.na(x) & x == cat), cs$nd$fx, cs$nd$fy, cs$w),
                 stringsAsFactors = FALSE)
    }))
  }))
  if (is.null(tab)) return(NULL)
  eje <- function(j) if (!is.na(s$ejes[j])) s$ejes[j] else
    var_label(d, scat_eje(if (j == 1) spec$xaxis else spec$yaxis, j)$var)
  list(tab = tab, cols = list(col_txt("c1", "Variable", 200), col_txt("c2", t_("Categoría"), 120), col_txt("c3", t_("Papel"), 70),
    col_num("c4", "n", "n", 0, 70), col_num("c5", eje(1), "coord", 3), col_num("c6", eje(2), "coord", 3),
    col_num("c7", t_("Ajuste"), "coord", 3)))
}
# La columna «Papel» se puede ocultar
scat_categorias_cols <- function(t) { if (!is.null(t)) t$cols[[3]]$tipo <- "papel"; t }

# Cruce de dos agrupaciones ------------------------------------------------------------------
scat_cruce_tipos <- c(n = "Casos (n)", pct = "% de fila")

scat_cruce_con <- function(net, grupo = NULL, con = NULL) {
  a <- scat_agrupaciones(net)
  otras <- a[a != scat_agrupacion(net, grupo)]
  if (!length(otras)) return(NULL)
  if (length(con) == 1 && con %in% otras) con else otras[[1]]
}

scat_cruce <- function(net, spec, grupo = NULL, con = NULL) {
  g <- scat_agrupacion(net, grupo)
  h <- scat_cruce_con(net, grupo, con)
  if (is.null(g) || is.null(h)) return(NULL)
  cs <- scat_casos(net, spec)
  t <- stats::xtabs(cs$w ~ droplevels(factor(cs$nd[[g]])) + droplevels(factor(cs$nd[[h]])))
  tab <- data.frame(c1 = scat_grupo_corto(rownames(t)), stringsAsFactors = FALSE)
  cols <- list(col_txt("c1", scat_agrupacion_nombre(net, g), 200))
  nom <- sub(" · .*$", "", scat_agrupacion_nombre(net, h))
  for (k in seq_len(ncol(t))) {
    tab[[paste0("n", k)]] <- as.numeric(t[, k])
    tab[[paste0("p", k)]] <- 100 * as.numeric(t[, k]) / rowSums(t)
    cab <- scat_grupo_corto(colnames(t)[k])
    total <- sum(t[, k])
    cols <- c(cols, list(
      col_num(paste0("n", k), paste0(cab, "\nn = ", fmt_int(round(total)), "\n", fmt_num(100 * total / sum(t), 1), "%"), "n", 0),
      col_num(paste0("p", k), paste0(cab, "\n", nom, "\n", t_("% de fila")), "pct", 1, 110)))
  }
  list(tab = tab, cols = cols)
}

# Proveedores --------------------------------------------------------------------------------
# Los desplegables (solución, agrupación y cruce) son comunes a varias tablas: los dibuja el módulo
# encima de ellas y aquí solo se leen.
scat_opts <- function(input) list(sol = input$scat_sol, grupo = input$scat_grupo, con = input$scat_con)

# Filtro por variable de las tablas largas: la columna que lleva la variable en cada una. En las medias
# de los grupos, las filas de los ejes se eligen juntas (cambian de nombre con la solución).
scat_filtro_col <- c(scat_categorias = "c1", scat_perfil = "c1", scat_rasgos = "c2")
scat_ejes <- "Ejes del gráfico"

scat_filtro_opciones <- function(clave, d, net, spec) {
  cs <- scat_casos(net, spec)
  vars <- cs$vars
  if (clave == "scat_categorias") vars <- vars[!vapply(cs$nd[vars], is.numeric, TRUE)]
  c(if (clave == "scat_perfil") t_(scat_ejes), unique(vapply(vars, function(v) var_label(d, v), "", USE.NAMES = FALSE)))
}

# Deja solo las filas de las variables elegidas (ninguna = todas)
scat_filtrar <- function(t, clave, sel) {
  col <- scat_filtro_col[clave]
  sel <- unlist(sel)
  if (is.null(t) || is.na(col) || !length(sel)) return(t)
  x <- t$tab[[col]]
  if (clave == "scat_perfil") x[startsWith(x, paste0(t_("Eje"), " ")) & t$tab$c2 == ""] <- t_(scat_ejes)
  # una selección que no es de este análisis (queda de otro anterior) no filtra
  if (!any(sel %in% x) && clave != "scat_rasgos") return(t)
  t$tab <- t$tab[x %in% sel, , drop = FALSE]
  rownames(t$tab) <- NULL
  t
}

# Un proveedor a partir de la función que prepara la tabla (datos(d, net, spec) lee spec$scat_*)
prov_scat <- function(clave, titulo, tipos, datos, ayuda, vacio, nota = function(d, net, spec) "") {
  con_op <- function(spec, op) {
    spec$scat_sol <- op$sol; spec$scat_grupo <- op$grupo; spec$scat_con <- op$con; spec$scat_filtro <- op$filtro; spec
  }
  filtrada <- function(d, net, spec) scat_filtrar(datos(d, net, spec), clave, spec$scat_filtro)
  nota_filtro <- function(d, net, spec) paste(c(nota(d, net, spec),
    if (!is.na(scat_filtro_col[clave]) && length(spec$scat_filtro)) paste0(t_("Solo: "), paste(unlist(spec$scat_filtro), collapse = ", "), ".")),
    collapse = " ")
  list(
    type = "factorial", titulo = titulo, resultado = titulo, tipos = tipos,
    opts = function(input) c(scat_opts(input), list(filtro = input[[paste0("tabla_filtro_", clave)]])),
    filtro = if (!is.na(scat_filtro_col[clave])) function(d, net, spec) scat_filtro_opciones(clave, d, net, spec),
    ui_extra = function(ns, op) NULL,
    hint = function(op) paste(ayuda, t_("Pulsa el título de una columna para ordenar.")),
    build = function(d, net, spec, op, ocultas) {
      spec <- con_op(spec, op)
      r <- scat_reactable(filtrada(d, net, spec), tipos, ocultas)
      if (!is.null(r)) r$note <- nota_filtro(d, net, spec)
      r
    },
    df = function(d, net, spec, tipos) scat_df(filtrada(d, net, spec), tipos),
    nota = nota_filtro,
    spec_extra = function(op, tipos) list(tabla = clave, tabla_cols = tipos, scat_sol = op$sol,
                                          scat_grupo = op$grupo, scat_con = op$con, scat_filtro = op$filtro),
    tipos_spec = function(spec) spec$tabla_cols,
    vacio = vacio)
}

# Solución y agrupación a las que se refiere una tabla guardada
scat_de <- function(d, net, spec, sol = FALSE, grupo = FALSE) {
  paste(c(if (sol) paste0(t_("Solución: "), scat_solucion(net, spec, spec$scat_sol)$nombre, "."),
          if (grupo) paste0(t_("Agrupación: "), scat_agrupacion_nombre(net, scat_agrupacion(net, spec$scat_grupo)), "."),
          scat_muestra_nota(d, spec, net)), collapse = " ")
}

proveedores_scat <- function() list(
  scat_varianza = prov_scat("scat_varianza", t_("Varianza explicada"), scat_varianza_tipos,
    function(d, net, spec) scat_varianza(net, spec, spec$scat_sol),
    t_("Cuánta información recoge cada eje representado. Los ejes rotados no tienen autovalor."),
    t_("No hay varianza que mostrar."),
    nota = function(d, net, spec) paste0(
      t_("Solución: "), scat_solucion(net, spec, spec$scat_sol)$nombre, ".",
      if (identical(attr(net, "loadings")$type, "mca")) t_(" Porcentajes de inercia corregidos, como en los ejes del gráfico."))),
  scat_contrib = prov_scat("scat_contrib", t_("Contribuciones de las variables"), scat_contrib_tipos,
    function(d, net, spec) scat_contrib(d, net, spec, spec$scat_sol),
    paste(t_("Qué variables activas construyen cada eje representado. La saturación es la correlación de la variable con el eje"),
          t_("(en correspondencias y datos mixtos, η²: la parte de la variación del eje que explica la variable; en las numéricas, r²). La contribución es el porcentaje"),
          t_("del eje que se debe a cada variable: las de cada columna suman 100.")),
    t_("No se han podido preparar las contribuciones."),
    nota = function(d, net, spec) paste0(t_("Solución: "), scat_solucion(net, spec, spec$scat_sol)$nombre, ".")),
  scat_categorias = prov_scat("scat_categorias", t_("Coordenadas de las categorías"), scat_categorias_tipos,
    function(d, net, spec) scat_categorias_cols(scat_categorias(d, net, spec)),
    paste(t_("Posición de cada categoría en el gráfico: el punto medio de los casos que la tienen."),
          t_("El ajuste (0 a 1) dice cuánto de la categoría recoge el plano: cerca de 0, su posición informa poco.")),
    t_("Solo hay coordenadas de categorías cuando hay variables activas categóricas."),
    nota = function(d, net, spec) scat_muestra_nota(d, spec, net)),
  scat_perfil = prov_scat("scat_perfil", t_("Medias de los grupos"), scat_perfil_tipos,
    function(d, net, spec) scat_perfil(d, net, spec, spec$scat_sol, spec$scat_grupo),
    paste(t_("Media de cada grupo en los dos ejes (en las unidades del gráfico) y en las variables numéricas; en las cualitativas,"),
          t_("porcentaje de cada categoría dentro del grupo. En la cabecera, el tamaño de cada grupo.")),
    t_("No hay grupos que describir."),
    nota = function(d, net, spec) scat_de(d, net, spec, sol = TRUE, grupo = TRUE)),
  scat_rasgos = prov_scat("scat_rasgos", t_("Rasgos de cada grupo"), scat_rasgos_tipos,
    function(d, net, spec) scat_rasgos(d, net, spec, spec$scat_grupo),
    paste(t_("Categorías y medias en las que cada grupo se aparta del total (p < 0,05): sirven para ponerle nombre. Cuanto mayor es el"),
          t_("valor test, más característico. Como los grupos se forman con las variables activas, en ellas la p es solo orientativa.")),
    t_("Ningún rasgo distingue a los grupos (o no hay grupos)."),
    nota = function(d, net, spec) scat_de(d, net, spec, grupo = TRUE)),
  scat_cruce = prov_scat("scat_cruce", t_("Cruce de agrupaciones"), scat_cruce_tipos,
    function(d, net, spec) scat_cruce(net, spec, spec$scat_grupo, spec$scat_con),
    t_("Cómo se reparten los casos de cada grupo de la agrupación elegida entre los de otra: cuánto coinciden."),
    t_("Hace falta más de una agrupación: marca otro método de conglomerados."),
    nota = function(d, net, spec) scat_de(d, net, spec, grupo = TRUE)))

# Encima de las tablas: qué tablas se ven (factores o grupos), de qué solución y agrupación,
# y las adicionales de cada vista. La solución solo se pregunta si hay más de una (rotaciones).
scat_controles <- function(ns, net, spec, previo = list()) {
  sols <- scat_soluciones(net, spec)
  grupos <- scat_agrupaciones(net)
  elegir <- function(x, ch) if (length(x) == 1 && x %in% ch) x else unname(ch)[1]
  ch_sol <- stats::setNames(names(sols), vapply(sols, `[[`, "", "nombre"))
  extras <- function(id, claves) if (length(claves)) shiny::checkboxGroupInput(ns(id), t_("Tablas adicionales"), inline = TRUE,
    choices = stats::setNames(claves, t_(unname(scat_extras[claves]))), selected = intersect(previo$extra, claves))
  de_factores <- if (isTRUE(attr(net, "loadings")$type %in% c("mca", "famd"))) "scat_categorias"
  de_grupos <- c(if (length(grupos)) "scat_rasgos", if (length(grupos) > 1) "scat_cruce")
  vista <- function(v, ...) shiny::conditionalPanel(
    paste0(if (v == "grupos") "input.scat_vista == 'grupos'" else "input.scat_vista != 'grupos'"), ns = ns, ...)
  shiny::div(style = "padding:16px 20px 0; border-top:1px solid #E3E3E3",
    if (length(grupos)) shiny::div(class = "mb-2",
      seg_radio(ns("scat_vista"), t_n(scat_vistas), elegir(previo$vista, scat_vistas), label = t_("Tablas que se muestran"))),
    shiny::div(class = "d-flex flex-wrap column-gap-4",
      if (length(sols) > 1) shiny::selectInput(ns("scat_sol"), t_("Solución (ejes)"), ch_sol, elegir(previo$sol, ch_sol), width = "320px"),
      if (length(grupos)) vista("grupos",
        shiny::selectInput(ns("scat_grupo"), t_("Agrupación"), grupos, elegir(previo$grupo, grupos), width = "320px")),
      if (length(grupos) > 1) shiny::conditionalPanel(
        "input.scat_vista == 'grupos' && input.scat_extra_g && input.scat_extra_g.indexOf('scat_cruce') >= 0", ns = ns,
        shiny::selectInput(ns("scat_con"), t_("Cruzar con"), grupos, elegir(previo$con, grupos[-1]), width = "320px"))),
    if (length(grupos)) shiny::tagList(vista("factorial", extras("scat_extra_f", de_factores)),
                                       vista("grupos", extras("scat_extra_g", de_grupos)))
    else extras("scat_extra_f", de_factores))
}

# Cuándo se ve cada tabla (condición del navegador); NULL = siempre
scat_condicion <- function(clave, hay_grupos) {
  grupo <- clave %in% scat_de_grupos
  extra <- if (clave %in% names(scat_extras)) {
    id <- if (grupo) "input.scat_extra_g" else "input.scat_extra_f"
    sprintf("%s && %s.indexOf('%s') >= 0", id, id, clave)
  }
  vista <- if (hay_grupos) if (grupo) "input.scat_vista == 'grupos'" else "input.scat_vista != 'grupos'"
  if (length(c(vista, extra))) paste(c(vista, extra), collapse = " && ")
}
