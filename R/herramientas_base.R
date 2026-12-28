# Herramientas de Datos que se copian tal cual en el script de R del proyecto --------------------------------
# Solo usan R base (y no_respuesta(), de escalas.R, que se copia con ellas): nada de t_() ni de caring2.

# Clave de grupo de una o varias variables: «Mujer × 18-29»; NA si falta alguna
clave_grupo <- function(datos, vars) {
  k <- do.call(paste, c(lapply(vars, function(v) as.character(datos[[v]])), sep = " × "))
  falta <- Reduce(`|`, lapply(vars, function(v) is.na(datos[[v]])))
  k[falta] <- NA
  k
}

# Pesos por calibración (raking): ajusta los pesos hasta que cada variable (o cruce de variables) tenga los
# porcentajes de `objetivos`, una lista de list(vars = c(...), p = c(categoría = proporción…)). Con un solo
# objetivo es la post-estratificación. `inicial`: pesos de partida; `recorte`: límites de los pesos respecto a
# su media (por ejemplo c(0.3, 3)); `total`: los pesos suman ese número (factor de elevación) en vez de dar
# media 1. Los casos sin valor en una variable de ajuste no se tocan en ese paso.
calcular_pesos <- function(datos, objetivos, inicial = NULL, recorte = NULL, total = NULL, iteraciones = 100) {
  n <- nrow(datos)
  w <- if (is.null(inicial)) rep(1, n) else as.numeric(inicial)
  w[is.na(w) | w < 0] <- 0
  claves <- lapply(objetivos, function(o) clave_grupo(datos, o$vars))
  for (it in seq_len(iteraciones)) {
    antes <- w
    for (j in seq_along(objetivos)) {
      p <- objetivos[[j]]$p; p <- p / sum(p); k <- claves[[j]]
      dentro <- !is.na(k) & k %in% names(p)
      base <- sum(w[dentro])
      for (cat in names(p)) {
        i <- which(dentro & k == cat)
        s <- sum(w[i])
        if (s > 0) w[i] <- w[i] * p[[cat]] * base / s
      }
    }
    if (length(recorte) == 2) {
      m <- mean(w[w > 0])
      w[w > 0] <- pmin(pmax(w[w > 0], recorte[1] * m), recorte[2] * m)
    }
    if (max(abs(w - antes)) < 1e-8 * max(1, mean(w))) break
  }
  if (!is.null(total)) w * total / sum(w) else w / mean(w)
}

# Una variable con un dato de su grupo para cada caso: la media, la mediana, la suma, el mínimo, el máximo, el
# número de casos del grupo o el % de una categoría. Con `peso`, la media, la suma, el número de casos y el %
# se ponderan.
por_grupos <- function(datos, var, por, estadistico = "media", categoria = NULL, peso = NULL) {
  n <- nrow(datos)
  k <- clave_grupo(datos, por)
  w <- if (is.null(peso)) rep(1, n) else as.numeric(datos[[peso]])
  x <- datos[[var]]
  if (estadistico == "pct") { y <- as.numeric(as.character(x) %in% categoria); y[is.na(x)] <- NA; x <- y }
  else x <- as.numeric(x)
  out <- rep(NA_real_, n)
  for (i in split(seq_len(n), k)) {
    ok <- i[!is.na(x[i]) & !is.na(w[i])]
    out[i] <- switch(estadistico,
      n = sum(w[i[!is.na(w[i])]]),
      media = if (length(ok)) sum(w[ok] * x[ok]) / sum(w[ok]) else NA,
      pct = if (length(ok)) 100 * sum(w[ok] * x[ok]) / sum(w[ok]) else NA,
      suma = if (length(ok)) sum(w[ok] * x[ok]) else NA,
      mediana = if (length(ok)) stats::median(x[ok]) else NA,
      minimo = if (length(ok)) min(x[ok]) else NA,
      maximo = if (length(ok)) max(x[ok]) else NA,
      stop("Estadístico desconocido: ", estadistico))
  }
  out
}

# Las categorías de `raras` pasan a ser una sola («Otras»), detrás de las demás y delante de NS/NC
agrupar_raras <- function(x, raras, otras = "Otras") {
  s <- as.character(x)
  s[s %in% raras] <- otras
  quedan <- setdiff(levels(x), raras)
  nr <- no_respuesta(quedan)
  factor(s, levels = unique(c(quedan[!nr], otras, quedan[nr])))
}

# Las categorías de `x` con el orden (y, si es ordinal, el carácter ordinal) de `modelo`. Si las categorías no
# son las mismas pero las dos variables traen códigos del archivo (SPSS, Stata) y coinciden, se emparejan por
# código y `x` toma también las etiquetas de `modelo`. Si no se puede, NULL.
copiar_categorias <- function(x, modelo) {
  cm <- attr(modelo, "codes", exact = TRUE)
  if (setequal(levels(x), levels(modelo))) {
    out <- factor(as.character(x), levels = levels(modelo), ordered = is.ordered(modelo))
  } else {
    cx <- attr(x, "codes", exact = TRUE)
    if (!length(cx) || !length(cm)) return(NULL)
    cod <- unname(cx[levels(x)])
    if (anyNA(cod) || !all(cod %in% cm)) return(NULL)
    etiqueta <- names(cm)[match(cx[as.character(x)], cm)]
    out <- factor(etiqueta, levels = union(levels(modelo), etiqueta[!is.na(etiqueta)]), ordered = is.ordered(modelo))
  }
  if (length(cm)) attr(out, "codes") <- cm
  out
}
