# Árbol de segmentación: tablas de nodos, clasificación e importancia, y «Sobre tus datos» -----------
# Los nodos se numeran como en el dibujo (arbol_build() los deja en attr(fit, "arbol")).

arbol_tipos_nodos <- function(spec) {
  comun <- c(n = "Casos (n)", pct = "% del total")
  if (identical(spec$metodo, "AID"))
    c(comun, media = "Media", sd = "Desviación típica", min = "Mínimo", mediana = "Mediana", max = "Máximo")
  else c(comun, dist = "% de cada categoría", pred = "Categoría más frecuente")
}
arbol_tipos_clas <- c(frec = "Casos", sens = "Sensibilidad", prec = "Precisión", f1 = "F1", espec = "Especificidad")
arbol_tipos_imp <- c(imp = "Importancia (%)", orden = "Orden")

# Una fila por nodo final, en el orden de su número en el dibujo. Columnas: las comunes y las del método.
arbol_nodos_parts <- function(net) {
  a <- attr(net, "arbol")
  o <- order(a$numeros)
  comun <- data.frame(nodo = a$numeros[o], def = a$defs[o], stringsAsFactors = FALSE)
  if (a$metodo == "AID") {
    m <- net$nodes[o, , drop = FALSE]
    return(cbind(comun, n = m[, "n"], pct = 100 * m[, "n"] / sum(m[, "n"]), media = m[, "mean"], sd = m[, "sd"],
                 min = m[, "min"], mediana = m[, "p50"], max = m[, "max"]))
  }
  f <- net$freq[o, , drop = FALSE]
  dist <- as.data.frame(100 * f / rowSums(f))
  names(dist) <- paste0("k", seq_len(ncol(f)))
  cbind(comun, n = rowSums(f), pct = 100 * rowSums(f) / sum(f), dist,
        pred = colnames(f)[apply(f, 1, which.max)], stringsAsFactors = FALSE)
}

# Definiciones de las columnas: id, rótulo, medida a la que pertenece y formato
arbol_nodos_columnas <- function(net) {
  a <- attr(net, "arbol")
  col <- function(id, name, tipo, dec = NULL, ...)
    list(id = id, name = name, tipo = tipo, cell = if (!is.null(dec)) function(v) fmt_num(v, dec), ...)
  comun <- list(col("nodo", t_("Nodo"), "", 0, minWidth = 60), col("def", t_("Definición"), "", align = "left", minWidth = 260),
                col("n", "n", "n", 0, minWidth = 70), col("pct", t_("% del total"), "pct", 1))
  if (a$metodo == "AID")
    return(c(comun, list(col("media", t_("Media"), "media", 2), col("sd", t_("Desv. típica"), "sd", 2),
                         col("min", t_("Mínimo"), "min", 2), col("mediana", t_("Mediana"), "mediana", 2),
                         col("max", t_("Máximo"), "max", 2))))
  cats <- colnames(net$freq)
  c(comun, lapply(seq_along(cats), function(j) col(paste0("k", j), paste0("% ", cats[j]), "dist", 1)),
    list(col("pred", t_("Categoría más frecuente"), "pred", align = "left", minWidth = 140)))
}

# De las partes numéricas, la tabla de texto para los informes
arbol_texto <- function(pr, defs, tipos) {
  ver <- Filter(function(x) !nzchar(x$tipo) || is.null(tipos) || x$tipo %in% tipos, defs)
  df <- lapply(ver, function(x) if (is.null(x$cell)) as.character(pr[[x$id]]) else x$cell(pr[[x$id]]))
  names(df) <- vapply(ver, `[[`, "", "name")
  df <- as.data.frame(df, check.names = FALSE, stringsAsFactors = FALSE)
  # Columnas con un título común (las categorías pronosticadas): cabecera de dos filas en informes y exportaciones
  grupo <- vapply(ver, function(x) x$grupo %||% "", "")
  if (any(nzchar(grupo))) {
    g <- grupo[-1]
    nuevo <- c(TRUE, !nzchar(g[-1]) | g[-1] != g[-length(g)])
    ultimo <- c(nuevo[-1], TRUE)
    attr(df, "cab_superior") <- data.frame(texto = g[nuevo], desde = which(nuevo) + 1L, hasta = which(ultimo) + 1L,
                                           stringsAsFactors = FALSE)
  }
  df
}

arbol_ponderado <- function(net) any(abs(net$w - 1) > 1e-8)

arbol_nodos_nota <- function(net) {
  a <- attr(net, "arbol")
  if (a$metodo == "AID") {
    s <- summary(net)
    nota <- paste0(t_("Los nodos explican el %s %% de la varianza (R² = %s).", fmt_num(100 * s$r2, 1), fmt_num(s$r2, 3)))
  } else {
    s <- summary(net)
    nota <- t_("V de Cramér entre la variable explicada y el nodo: %s.", fmt_num(s$CramersV, 3))
  }
  if (arbol_ponderado(net))
    nota <- paste(nota, t_("Casos ponderados. La importancia de las variables no se calcula con ponderación."))
  nota
}

# V de Cramér de una tabla de frecuencias, sin las filas ni las columnas vacías (las categorías que nunca se
# pronostican); NA si queda una sola fila o columna
arbol_v <- function(m) {
  m <- m[rowSums(m) > 0, colSums(m) > 0, drop = FALSE]
  k <- min(dim(m)) - 1
  if (k < 1) return(NA_real_)
  e <- outer(rowSums(m), colSums(m)) / sum(m)
  sqrt(sum((m - e)^2 / e) / (sum(m) * k))
}

# Clasificación (solo CHAID): cada caso se asigna a la categoría más frecuente de su nodo. Cada categoría lleva su
# sensibilidad, precisión, F1 y especificidad frente a las demás; la fila «Total», su media ponderada por los casos
# (la de la sensibilidad es el % de aciertos). Una categoría que nunca se pronostica no tiene precisión («—») y
# en el total cuenta como 0, lo mismo que su F1.
arbol_clas_parts <- function(net) {
  if (!inherits(net, "mchaid")) return(NULL)
  cl <- mchaid::classification(net)
  m <- rbind(cl$class, colSums(cl$class))
  cats <- colnames(cl$class)
  num <- as.data.frame(m)
  names(num) <- paste0("k", seq_along(cats))
  total <- rowSums(m)
  casos <- rowSums(cl$class)
  medida <- function(k) unname(c(cl$stats[, k], sum(cl$stats[, k] * casos, na.rm = TRUE) / cl$N))
  list(tabla = cbind(data.frame(obs = c(cats, "Total"), stringsAsFactors = FALSE), num, total = total,
                     sens = medida("sensitivity"), prec = medida("ppv"), f1 = medida("f1"), espec = medida("specificity")),
       cats = cats, pct = cl$pct_correct, base = 100 * max(rowSums(cl$class)) / cl$N, v = arbol_v(cl$class))
}
arbol_clas_columnas <- function(cats) {
  col <- function(id, name, tipo, dec = NULL, ...)
    list(id = id, name = name, tipo = tipo, cell = if (!is.null(dec)) function(v) fmt_num(v, dec), ...)
  c(list(col("obs", t_("Observado"), "", align = "left", minWidth = 160)),
    lapply(seq_along(cats), function(j) col(paste0("k", j), cats[j], "frec", 0, grupo = t_("Pronosticado"), minWidth = 100)),
    list(col("total", "Total", "frec", 0), col("sens", t_("Sensibilidad (%)"), "sens", 1, minWidth = 130),
         col("prec", t_("Precisión (%)"), "prec", 1, minWidth = 110), col("f1", t_("F1 (%)"), "f1", 1),
         col("espec", t_("Especificidad (%)"), "espec", 1, minWidth = 135)))
}
arbol_clas_nota <- function(net) {
  p <- arbol_clas_parts(net)
  if (is.null(p)) return("")
  # lambda: parte de los errores de asignar a todos la categoría más frecuente que el árbol evita
  medidas <- t_("reducción del error λ = %s", fmt_num(max(0, (p$pct - p$base) / (100 - p$base)), 3))
  if (!is.na(p$v)) medidas <- paste0(medidas, "; ", t_("V de Cramér de la tabla = %s", fmt_num(p$v, 3)))
  t_("El árbol acierta el %s %% de los casos; asignando a todos la categoría más frecuente se acertaría el %s %% (%s).",
     fmt_num(p$pct, 1), fmt_num(p$base, 1), medidas)
}

# Bajo la tabla, además, las tres medidas del conjunto (las de la fila «Total») y qué es cada una
arbol_clas_nota_tabla <- function(net) {
  t <- arbol_clas_parts(net)$tabla
  total <- t[nrow(t), ]
  paste(arbol_clas_nota(net),
        t_("En conjunto, ponderando cada categoría por sus casos: sensibilidad (%% de aciertos) %s %%, precisión %s %%, F1 %s %% y especificidad %s %%.",
           fmt_num(total$sens, 1), fmt_num(total$prec, 1), fmt_num(total$f1, 1), fmt_num(total$espec, 1)),
        t_("Sensibilidad: aciertos entre los observados en la categoría. Precisión: aciertos entre los pronosticados en ella. F1: media armónica de las dos anteriores. Especificidad: casos de las demás que no se le asignan."))
}

# Importancia de cada explicativa (permutaciones, con semilla): NULL con ponderación
arbol_imp_parts <- function(net) {
  if (arbol_ponderado(net)) return(NULL)
  set.seed(1)
  m <- mchaid::importance(net, nrep = 20L)
  df <- data.frame(var = colnames(m), imp = 100 * m["raw", ], orden = m["rank", ], stringsAsFactors = FALSE)
  df[order(df$orden), , drop = FALSE]
}
arbol_imp_columnas <- function() list(
  list(id = "var", name = "Variable", tipo = "", align = "left", minWidth = 220, cell = NULL),
  list(id = "imp", name = t_("Importancia (%)"), tipo = "imp", cell = function(v) fmt_num(v, 1)),
  list(id = "orden", name = t_("Orden"), tipo = "orden", cell = function(v) fmt_num(v, 0)))

proveedores_arbol <- function() {
  prov <- function(clave, titulo, resultado, tipos, hint, parts, columnas, nota) list(
    type = "arbol", titulo = titulo, resultado = resultado, tipos = tipos,
    opts = function(input) list(), ui_extra = function(ns, op) NULL, hint = function(op) hint,
    build = function(d, net, spec, op, ocultas) {
      pr <- parts(net)
      if (is.null(pr)) return(NULL)
      medidas <- if (is.function(tipos)) tipos(spec) else tipos
      r <- tabla_medidas(pr, columnas(net), medidas, ocultas)
      r$note <- nota(net)
      r
    },
    df = function(d, net, spec, tipos) { pr <- parts(net); if (!is.null(pr)) arbol_texto(pr, columnas(net), tipos) },
    nota = function(d, net, spec) nota(net),
    spec_extra = function(op, tipos) list(tabla = clave, tabla_cols = tipos),
    tipos_spec = function(spec) spec$tabla_cols,
    vacio = t_("No se ha podido preparar la tabla."))
  list(
    nodos = prov("nodos", t_("Nodos finales"), t_("Nodos finales"), arbol_tipos_nodos,
      t_("Cada fila es un grupo de casos al final de una rama, con el mismo número que en el árbol. Pulsa el título de una columna para ordenar."),
      arbol_nodos_parts, arbol_nodos_columnas, arbol_nodos_nota),
    clasificacion = prov("clasificacion", t_("Clasificación"), t_("Clasificación"), arbol_tipos_clas,
      t_("Cada caso se asigna a la categoría más frecuente de su nodo. Las filas son lo observado y las columnas lo pronosticado."),
      function(net) arbol_clas_parts(net)$tabla, function(net) arbol_clas_columnas(colnames(net$freq)), arbol_clas_nota_tabla),
    importancia = prov("importancia", t_("Importancia de las variables"), t_("Importancia"), arbol_tipos_imp,
      t_("Cuánto empeora el árbol si los valores de cada variable se barajan al azar, en porcentaje del total. Una variable que no divide ningún nodo queda en cero."),
      arbol_imp_parts, function(net) arbol_imp_columnas(), function(net) ""))
}

# «Sobre tus datos» --------------------------------------------------------------------------------
explain_arbol <- function(d, spec, net) {
  a <- attr(net, "arbol")
  aid <- a$metodo == "AID"
  primera <- names(net$predictors)[net$paths[[1]][[1]]$v]
  pr <- arbol_nodos_parts(net)
  nodo <- function(i) htmltools::HTML(paste0("<strong>", htmltools::htmlEscape(pr$def[i]), "</strong> (", t_("nodo"), " ", pr$nodo[i], ")"))
  resultado <- if (aid) {
    hi <- which.max(pr$media); lo <- which.min(pr$media)
    s <- summary(net)
    shiny::tagList(
      ex_p(t_("La media más alta, "), fmt_num(pr$media[hi], 1), t_(", está en "), nodo(hi), "."),
      ex_p(t_("La más baja, "), fmt_num(pr$media[lo], 1), t_(", en "), nodo(lo), "."),
      ex_p(t_("Los nodos explican el %s %% de la varianza (R² = %s).", fmt_num(100 * s$r2, 1), fmt_num(s$r2, 3))))
  } else ex_p(arbol_clas_nota(net))
  shiny::tagList(
    ex_sec(t_("Qué se analiza"),
      ex_p(t_("Se explica "), ex_var(d, spec$dep), t_(" a partir de "), ex_vars(d, spec$vars), ".",
           if (length(spec$weight) && nzchar(spec$weight)) shiny::tagList(t_(" Los cálculos están ponderados por "), ex_var(d, spec$weight), ".")),
      ex_p(if (aid) t_("Como la variable explicada es numérica, se usa <strong>AID</strong>: compara las medias con pruebas F.")
           else t_("Como la variable explicada es categórica, se usa <strong>CHAID</strong>: compara las distribuciones con pruebas de χ²."))),
    ex_sec(t_("Cómo se construye"),
      ex_p(t_("En cada nodo se juntan las categorías de cada variable que no se diferencian de forma significativa y se divide por la variable que mejor separa (la de menor p, con la corrección de Bonferroni). Se repite hasta que no quedan diferencias significativas (p < %s) o los nodos serían demasiado pequeños (%s casos para dividir y %s en cada nodo nuevo).",
                   fmt_num(a$spltalpha, 3), a$minsplit, a$minnode)),
      if (length(spec$forcevars)) ex_p(t_("Las primeras divisiones se han <strong>forzado</strong> con "), ex_vars(d, spec$forcevars), t_(" (marcadas con un asterisco en el árbol)."))),
    ex_sec(t_("En tus datos"),
      ex_p(t_("La primera división es por <strong>"), htmltools::htmlEscape(primera), t_("</strong>. El árbol termina en <strong>"), a$nodos, t_("</strong> nodos finales.")),
      resultado,
      ex_p(t_("Las pruebas sirven para construir el árbol y describir lo que separa, no para generalizar: las variables se han elegido por ser las que más separan en estos datos."))))
}
