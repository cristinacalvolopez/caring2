# Baterías de preguntas -----------------------------------------------------------------------------------------
# Varias preguntas seguidas (o con el mismo principio del nombre) que se responden con las mismas categorías:
# «Confianza en: el Gobierno / los jueces / la prensa…», todas con «Mucha · Bastante · Poca · Ninguna».
# Se detectan para ofrecer en un solo sitio lo que suele hacerse con ellas: igualar el orden de las categorías,
# crear un índice, un conjunto de respuesta múltiple, recodificarlas todas a la vez o agruparlas en la lista.

# Las categorías que cuentan (sin NS/NC), sin importar mayúsculas ni el orden
firma_categorias <- function(x) {
  if (!is.factor(x)) return(NA_character_)
  lv <- levels(x); lv <- lv[!no_respuesta(lv)]
  if (length(lv) < 2 || length(lv) > 12) return(NA_character_)
  paste(sort(tolower(trimws(lv))), collapse = "\r")
}

# Principio del nombre que comparten las de una batería: p12_1, p12_2 → p12; conf_gob, conf_jue → conf
raiz_nombre <- function(v) {
  r <- sub("[_.]?[0-9]+[a-z]?$", "", v)
  if (identical(r, v)) r <- sub("[_.][^_.]+$", "", v)
  if (identical(r, v)) r <- sub("[a-z]$", "", v)            # p12a, p12b → p12
  r
}

detectar_baterias <- function(d, min_vars = 3) {
  vs <- names(d)
  if (!length(vs)) return(list())
  firma <- vapply(vs, function(v) firma_categorias(d[[v]]), "")
  usada <- stats::setNames(rep(FALSE, length(vs)), vs)
  grupos <- list()
  # 1) seguidas en los datos con las mismas categorías
  r <- rle(ifelse(is.na(firma), paste0("\n", seq_along(vs)), firma))
  fin <- cumsum(r$lengths); ini <- fin - r$lengths + 1
  for (k in which(r$lengths >= min_vars & !startsWith(r$values, "\n"))) {
    g <- vs[ini[k]:fin[k]]
    grupos[[length(grupos) + 1]] <- g; usada[g] <- TRUE
  }
  # 2) sueltas con el mismo principio del nombre y las mismas categorías
  libres <- vs[!usada & !is.na(firma)]
  if (length(libres)) {
    clave <- paste(firma[libres], raiz_nombre(libres), sep = "\n")
    for (cl in unique(clave)) {
      g <- libres[clave == cl]
      if (length(g) >= min_vars && nzchar(raiz_nombre(g[1]))) grupos[[length(grupos) + 1]] <- g
    }
    grupos <- grupos[order(vapply(grupos, function(g) match(g[1], vs), 1L))]
  }
  lapply(grupos, function(g) {
    lv <- lapply(g, function(v) levels(d[[v]]))
    p <- propuesta_nombre_etiqueta(d, g)
    list(vars = g, niveles = lv[[1]], mismo_orden = all(vapply(lv, identical, TRUE, lv[[1]])),
         nombre = p$name, etiqueta = p$label)
  })
}
