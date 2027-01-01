# Guardar en los datos las puntuaciones y los conglomerados de la nube de puntos (o los segmentos del árbol) --
# El paso del historial («scores») no recalcula el análisis: guarda, para cada combinación de respuestas en las
# variables activas, su puntuación y su grupo. Con las mismas respuestas todos los métodos dan el mismo valor,
# así que no depende del orden de las filas y los valores no cambian solos.
# list(op = "scores", by = activas, requiere = pasivas y peso, claves = combinaciones,
#      vars = list(list(to, label, grupo = grupo de variables, valores, niveles = solo en conglomerados y segmentos)),
#      origen = "arbol" en los segmentos, perdidos = TRUE si en el árbol los perdidos son una categoría)

# Una clave por caso con sus respuestas en `by`; NA si al caso le falta algo de `by` o de `requiere`
clave_casos <- function(d, by, requiere = NULL, perdidos = FALSE) {
  k <- do.call(paste, c(lapply(unname(as.list(d[by])), as.character), sep = "\u001f"))
  completas <- c(if (!perdidos) by, requiere)          # con `perdidos`, a `by` le puede faltar algo
  if (length(completas)) k[!stats::complete.cases(d[completas])] <- NA
  k
}

aplicar_puntuaciones <- function(d, s) {
  by <- as.character(unlist(s$by)); requiere <- as.character(unlist(s$requiere))
  for (v in c(by, requiere)) need_var(d, v)
  i <- match(clave_casos(d, by, requiere, isTRUE(s$perdidos)), as.character(unlist(s$claves)))
  grupos <- vgroups(d)
  for (nv in s$vars) {
    valid_new_name(d, nv$to)
    x <- unlist(nv$valores)[i]
    niveles <- as.character(unlist(nv$niveles))
    if (length(niveles)) x <- factor(niveles[x], levels = niveles, ordered = isTRUE(nv$ordenada))
    attr(x, "label") <- nv$label
    d[[nv$to]] <- x
    g <- nv$grupo
    grupos[[g]] <- list(name = g, vars = unique(c(grupos[[g]]$vars, nv$to)))
  }
  attr(d, "vgroups") <- grupos
  d
}

codigo_puntuaciones <- function(s) {
  by <- as.character(unlist(s$by)); todas <- unique(c(by, as.character(unlist(s$requiere))))
  largo <- function(x) paste(deparse(x), collapse = "\n  ")
  completas <- if (isTRUE(s$perdidos)) as.character(unlist(s$requiere)) else todas
  c(if (identical(s$origen, "arbol")) "# Árbol de segmentación: a cada combinación de respuestas, lo de su nodo final"
    else "# Puntuaciones y conglomerados de la nube de puntos: a cada combinación de respuestas, su valor",
    paste0("clave <- do.call(paste, c(lapply(unname(as.list(datos[", qv(by), "])), as.character), sep = \"\\037\"))"),
    if (length(completas)) paste0("clave[!stats::complete.cases(datos[", qv(completas), "])] <- NA"),
    paste0("claves <- ", largo(as.character(unlist(s$claves)))),
    unlist(lapply(s$vars, function(nv) {
      niveles <- as.character(unlist(nv$niveles))
      c(paste0(col(nv$to), " <- ", largo(unname(unlist(nv$valores))), "[match(clave, claves)]"),
        if (length(niveles)) paste0(col(nv$to), " <- factor(", qv(niveles), "[", col(nv$to), "], levels = ", qv(niveles),
                                    if (isTRUE(nv$ordenada)) ", ordered = TRUE", ")"),
        paste0("attr(", col(nv$to), ", \"label\") <- ", q(nv$label)))
    })))
}

# Lo que se puede guardar de una nube (o de un árbol): data.frame(id, clase, nombre propuesto, etiqueta, marcado)
puntuaciones_opciones <- function(d, net, spec) {
  fila <- function(id, clase, nombre, etiqueta, marcado)
    data.frame(id = id, clase = clase, nombre = nombre, etiqueta = etiqueta, marcado = marcado, stringsAsFactors = FALSE)
  if (es_arbol(net)) {
    libre <- function(x) { while (x %in% names(d)) x <- paste0(x, "_2"); x }
    return(rbind(
      fila("segmento", "segmento", libre("segmento"), paste0(t_("Segmentos"), ": ", var_label(d, spec$dep)), TRUE),
      fila("prediccion", "prediccion", libre("prediccion"), paste0(t_("Predicción"), ": ", var_label(d, spec$dep)), FALSE)))
  }
  l <- attr(net, "loadings")
  if (is.null(l)) return(NULL)
  pca <- identical(l$type, "pca")
  fx <- scat_eje(spec$xaxis, 1L)$factor; fy <- scat_eje(spec$yaxis, 2L)$factor    # NA: hay una variable
  # factores que hay: en datos mixtos, uno por variable numérica y categorías menos una por cada categórica
  tope <- switch(l$type, pca = length(spec$vars),
    famd = sum(vapply(d[spec$vars], function(x) if (is.numeric(x)) 1 else nlevels(droplevels(factor(x))) - 1, 1)),
    sum(vapply(d[spec$vars], nlevels, 1L)) - 1L)
  n <- min(max(axes_int(spec$nfactors, 2L), fx, fy, na.rm = TRUE), tope)
  pref <- if (pca) "CP" else "F"
  out <- lapply(seq_len(n), function(i) fila(paste0("f", i), "factor", paste0(pref, i),
    paste0(t_("Puntuación"), " ", pref, i, " (",
           switch(l$type, pca = t_("componentes principales"), famd = t_("datos mixtos"), t_("correspondencias")), ")"),
    i %in% c(fx, fy)))
  # las rotaciones: cada componente rotado, una vez, aunque salga en varios planos
  vistos <- character()
  for (sol in Filter(function(s) !is.null(s$rot), scat_soluciones(net, spec))) for (j in 1:2) {
    rc <- sol$ejes[j]; clave <- paste0("r:", sol$rot, ":", sub("RC", "", rc))
    if (clave %in% vistos) next
    vistos <- c(vistos, clave)
    out <- c(out, list(fila(clave, "rotado", paste0(rc, "_", sol$rot), paste0(t_("Puntuación"), " ", rc, " (", sol$rot, ")"), FALSE)))
  }
  ag <- scat_agrupaciones(net)
  if (length(ag)) {
    base <- sub("\\(.*$", "", ag); k <- sub("^0+", "", sub("^.*\\((.*)\\)$", "\\1", ag))
    pre <- ifelse(base %in% c("Grupos", "Groups"), "grupos", paste0("grupos_", tolower(base)))
    out <- c(out, lapply(seq_along(ag), function(i) fila(paste0("g:", ag[[i]]), "grupo", paste0(pre[i], "_", k[i]),
      paste0(t_("Conglomerados"), ": ", names(ag)[i]), i == 1)))
  }
  out <- do.call(rbind, out)
  repeat {                                                          # sin chocar con las variables que ya hay
    choca <- out$nombre %in% names(d) | duplicated(out$nombre)
    if (!any(choca)) break
    out$nombre[choca] <- paste0(out$nombre[choca], "_2")
  }
  out
}

# Número de grupo de cada etiqueta («Grupo: 2», «Pam: 2»). El grupo residual de las comunidades
# («Louvain: resto») va detrás del último numerado
numero_grupo <- function(x) {
  s <- as.character(x)
  n <- suppressWarnings(as.integer(gsub("^.*\\D", "", s)))
  resto <- es_grupo_resto(s)
  if (any(resto)) n[resto] <- max(c(0L, suppressWarnings(as.integer(gsub("^.*\\D", "", c(s, levels(x)))))), na.rm = TRUE) + 1L
  n
}
es_grupo_resto <- function(x) grepl(": (resto|rest|resta)$", x)

# Con muestra dibujada, netCoin numera PAM y jerárquico según los casos de la muestra: se deja la numeración
# que se vio. `todos`: el número de cada caso con todos; `visto`: el de los casos dibujados (posiciones `en`).
renumerar <- function(todos, visto, en) {
  k <- max(todos, visto, na.rm = TRUE)
  cruce <- table(factor(todos[en], seq_len(k)), factor(visto, seq_len(k)))
  nuevo <- rep(NA_integer_, k)
  for (g in order(rowSums(cruce), decreasing = TRUE)) if (sum(cruce[g, ])) {
    libres <- setdiff(seq_len(k), nuevo)
    nuevo[g] <- libres[which.max(cruce[g, libres])]
  }
  nuevo[is.na(nuevo)] <- setdiff(seq_len(k), nuevo)
  nuevo[todos]
}

# Calcula con todos los casos lo elegido (`elegidas`: filas de puntuaciones_opciones() con el nombre final) y
# devuelve el paso del historial.
paso_puntuaciones <- function(d, net, spec, elegidas) {
  if (!NROW(elegidas)) stop(if (es_arbol(net)) t_("Marca al menos una variable.") else t_("Marca al menos una puntuación o un grupo."))
  nombres <- trimws(elegidas$nombre)
  for (k in seq_along(nombres)) valid_new_name(d, nombres[k])
  if (anyDuplicated(nombres)) stop(t_("Hay nombres repetidos."))
  if (es_arbol(net)) { elegidas$nombre <- nombres; return(paso_arbol(d, net, spec, elegidas)) }
  activas <- as.character(spec$vars)
  requiere <- unique(c(scat_pasivas(spec), if (length(spec$weight) && nzchar(spec$weight)) spec$weight))
  base <- spec
  base$maxn <- nrow(d)
  base$biplot_act <- base$biplot_pas <- base$procrustes <- base$overlap <- NULL   # un punto por caso, sin mover
  base$passive <- scat_pasivas(spec)
  base$comunidades <- NULL                                          # ver «grupo», abajo
  base$axes <- intersect(spec$axes, axes_rotations)
  nube <- function(s) suppressWarnings(suppressMessages(net_build(d, s)))
  todos <- nube(base)
  id_nodo <- function(n) as.character(n$nodes[[n$options$nodeName]])
  casos <- id_nodo(todos)
  filas <- match(casos, rownames(d))
  fx <- scat_eje(spec$xaxis, 1L)$factor; fy <- scat_eje(spec$yaxis, 2L)$factor
  # con jitter las coordenadas de la nube dibujada están movidas: las de `todos` no
  factor_i <- function(i) {
    if (isTRUE(i == fx)) return(todos$nodes$fx)
    if (isTRUE(i == fy)) return(todos$nodes$fy)
    s <- base; s$xaxis <- i; s$yaxis <- if (i == 1) 2 else 1
    s$nclusters <- "0"; s$clusters <- s$axes <- NULL
    n <- nube(s)
    n$nodes$fx[match(casos, id_nodo(n))]
  }
  rotado <- function(rot, j) {
    for (sol in scat_soluciones(todos, base)) if (identical(sol$rot, rot) && paste0("RC", j) %in% sol$ejes)
      return(as.numeric(todos$layouts[[sol$plano]][, match(paste0("RC", j), sol$ejes)]))
    stop(t_("No se ha podido calcular la rotación."))
  }
  claves <- clave_casos(d, activas, requiere)[filas]
  una <- !duplicated(claves)
  vars <- lapply(seq_len(nrow(elegidas)), function(k) {
    id <- elegidas$id[k]; niveles <- NULL
    x <- switch(elegidas$clase[k],
      factor = factor_i(as.integer(sub("f", "", id))),
      rotado = { p <- strsplit(id, ":")[[1]]; rotado(p[2], p[3]) },
      grupo = {
        columna <- sub("^g:", "", id)
        visto <- numero_grupo(net$nodes[[columna]])
        resto <- visto[es_grupo_resto(net$nodes[[columna]])]
        en <- match(id_nodo(net), casos)
        nc <- attr(net, "nodoCaso")                       # casos iguales juntos: cada caso, con el grupo de su punto
        if (!is.null(nc)) { visto <- visto[nc]; en <- match(names(nc), casos)[!is.na(visto)]; visto <- visto[!is.na(visto)] }
        # Las comunidades cambian si se calculan con otros casos: se guardan las que se ven, y los casos cuyas
        # respuestas no están entre los dibujados quedan sin grupo
        g <- if (sub("\\(.*$", "", columna) %in% comunidad_metodos) visto[match(claves, claves[en])]
             else renumerar(numero_grupo(todos$nodes[[columna]]), visto, en)
        niveles <- paste(t_("Grupo"), seq_len(max(g, na.rm = TRUE)))
        if (length(resto)) niveles[resto[1]] <- t_("Resto")
        g
      })
    compact(list(to = nombres[k], label = elegidas$etiqueta[k],
                 grupo = if (identical(elegidas$clase[k], "grupo")) t_("Conglomerados") else t_("Puntuaciones"),
                 valores = unname(x[una]), niveles = niveles))
  })
  list(op = "scores", by = activas, requiere = requiere, claves = claves[una], vars = vars)
}

# Lo que se guarda de un árbol (`elegidas`, como en paso_puntuaciones()):
#   segmentos  variable nominal con un valor por nodo final, en el orden de sus números en el dibujo y rotulado
#              con las categorías que lo definen
#   predicción la media del nodo (AID) o su categoría más frecuente (CHAID, con el orden de la explicada)
# Basta con las variables que dividen algún nodo.
paso_arbol <- function(d, net, spec, elegidas) {
  a <- attr(net, "arbol")
  vars <- setdiff(as.character(spec$vars), spec$dep)
  # mchaid ordena las explicativas a su manera y las rotula con la etiqueta: se buscan por ese rótulo
  rotulos <- make.unique(unname(vapply(c(spec$dep, vars), function(v) var_label(d, v), "")), sep = " ")[-1]
  dividen <- unique(unlist(lapply(net$paths, function(p) vapply(p, function(x) as.integer(x$v), 0L))))
  usadas <- vars[sort(match(names(net$predictors)[dividen], rotulos))]
  perdidos <- isTRUE(spec$missing)
  # con quién entra en el árbol: con dato en la variable explicada (y peso) y, sin la casilla, en todas
  requiere <- unique(c(spec$dep, if (length(spec$weight) && nzchar(spec$weight)) spec$weight,
                       if (!perdidos) setdiff(vars, usadas)))
  claves <- clave_casos(d, usadas, requiere, perdidos)[a$filas]
  una <- !duplicated(claves) & !is.na(claves)
  nueva <- function(k) {
    if (elegidas$clase[k] == "segmento") {
      grupo <- t_("Segmentos")
      valores <- match(seq_along(a$numeros), order(a$numeros))[net$node]
      niveles <- a$defs[order(a$numeros)]
      ordenada <- NULL
    } else {
      grupo <- t_("Predicciones")
      if (a$metodo == "AID") {
        valores <- unname(net$nodes[net$node, "mean"]); niveles <- ordenada <- NULL
      } else {
        valores <- unname(apply(net$freq, 1, which.max))[net$node]
        niveles <- colnames(net$freq); ordenada <- if (isTRUE(a$ordenada)) TRUE
      }
    }
    compact(list(to = elegidas$nombre[k], label = elegidas$etiqueta[k], grupo = grupo,
                 valores = unname(valores[una]), niveles = niveles, ordenada = ordenada))
  }
  list(op = "scores", origen = "arbol", perdidos = perdidos, by = usadas, requiere = requiere, claves = claves[una],
       vars = lapply(seq_len(nrow(elegidas)), nueva))
}
