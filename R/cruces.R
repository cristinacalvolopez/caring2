# Explorar · Dos variables: cruces múltiples («tabla amplia») ---------------------------------------
#
# Varias variables en filas y varias en columnas, como en docs/ejemplo.xlsx: una cabecera de dos filas
# (la variable de columna y debajo sus categorías), una columna Total, un bloque de filas por cada variable
# de fila, y debajo de cada bloque la prueba de cada variable de columna. Plan en docs/PLAN_cruces.md.
#
# Tipos de variable:
#   categórica (ordinal incluida): en filas y en columnas. Prueba χ², V de Cramér.
#   conjunto de respuesta múltiple («mr:nombre»): en filas y en columnas, una fila/columna por opción; un caso
#       cuenta en todas las opciones que marca. Los % son sobre los casos que responden al conjunto, así que
#       suman más de 100%. No tiene χ² (las opciones no son excluyentes).
#   numérica: solo en filas. Media y desviación típica en cada columna, ANOVA (F, Sig., Eta) y prueba t de la media
#       de cada columna.
#
# Se calcula UNA vez (cruces_calcular: frecuencias ponderadas y sin ponderar, bases y pruebas) y de ese
# resultado salen todas las vistas (cruces_tabla: pantalla e informe; después, el Excel y el CSV).
#
# Cada variable no numérica se representa con una matriz de indicadores 0/1 (Z, casos × categorías u opciones).
# Así una sola fórmula sirve para todos los tipos: la frecuencia de la casilla (i, j) es la suma de pesos de los
# casos que están en la categoría i de la fila y en la j de la columna, y las bases de los porcentajes son:
#   vertical   → casos de la columna j (con dato en las dos variables)
#   horizontal → casos de la fila i (con dato en las dos variables)
#   total      → casos con dato en las dos variables
# Con dos categóricas coinciden con las sumas de siempre.
# La columna Total de un bloque cuenta todos los casos con dato en la variable de fila (tengan o no dato en la de columna).

# Un factor sin su nivel NA (si lo tuviera), conservando orden y ordinalidad.
cruces_limpio <- function(f) {
  lv <- levels(f); lv <- lv[!is.na(lv)]
  factor(as.character(f), levels = lv, ordered = is.ordered(f))
}

# Una variable preparada para cruzar: tipo, nombre, categorías (u opciones), casos con dato y, si no es numérica,
# su matriz de indicadores.
cruces_variable <- function(d, v, w, orden = "original", finales = TRUE, ordinales = FALSE) {
  if (startsWith(v, "mr:")) {
    s <- mr_find(d, v)
    inc <- mr_incidences(d, s)
    m <- as.matrix(inc)
    valida <- mr_validos(m)
    E <- !is.na(m)                                              # quién cuenta en la base de cada opción
    m[!E] <- 0
    if (orden %in% c("desc", "asc") && ncol(m) > 1) {
      j <- orden_pos(colSums(m[valida, , drop = FALSE] * w[valida]), orden, mr_nombres_orden(colnames(m), attr(inc, "extras")), finales)
      m <- m[, j, drop = FALSE]; E <- E[, j, drop = FALSE]
    }
    # E solo hace falta con la base por pregunta: si no, todas las opciones se calculan sobre los mismos casos
    return(list(var = v, tipo = "mr", label = mr_label(s), niveles = colnames(m), Z = m, valida = valida,
                E = if (any(!E[valida, , drop = FALSE])) E * 1))
  }
  need_var(d, v)
  x <- d[[v]]
  if (is.factor(x)) {
    dd <- d[v]; dd$.peso <- w
    f <- cruces_limpio(reordenar_categorias(dd, v, ".peso", orden, finales, ordinales)[[v]])
    Z <- 1 * outer(as.integer(f), seq_len(nlevels(f)), "==")
    Z[is.na(Z)] <- 0
    colnames(Z) <- levels(f)
    return(list(var = v, tipo = "cat", label = var_label(d, v), niveles = levels(f), f = f, Z = Z, valida = !is.na(f)))
  }
  if (is.numeric(x)) return(list(var = v, tipo = "num", label = var_label(d, v), x = x, valida = !is.na(x)))
  stop(t_("«%s» es de texto: no se puede usar en una tabla. Cambia su tipo en el paso Datos.", var_label(d, v)))
}

# Resumen de la prueba χ² de un cruce de dos categóricas (chisq_w), con la V de Cramér y las marcas de aviso:
#   a = no se puede calcular
#   c = la frecuencia esperada mínima es menor que 1
#   d = más del 20% de las casillas tienen una frecuencia esperada menor que 5
# c y d son criterios independientes y pueden salir juntos («c,d»), como en el modelo (docs/ejemplo.xlsx).
cruces_prueba <- function(a, b, w, mismas = FALSE) {
  vacio <- list(statistic = NA_real_, df = NA_real_, p = NA_real_, v = NA_real_, marca = "a")
  if (mismas) return(vacio)
  t <- tryCatch(chisq_w(a, b, w), error = function(e) NULL)
  if (is.null(t) || is.na(t$p) || is.na(t$statistic)) return(vacio)
  e <- t$expected
  marca <- paste(c(if (min(e) < 1) "c", if (mean(e < 5) > 0.2) "d"), collapse = ",")
  list(statistic = t$statistic, df = t$df, p = t$p, v = t$v, marca = marca)
}

# Media y desviación típica (con y sin ponderar) de una numérica, y sus casos
cruces_resumen_num <- function(x, w) {
  list(n_w = sum(w), n_sp = length(x),
       media_w = if (sum(w) > 0) sum(w * x) / sum(w) else NA_real_, sd_w = wsd(x, w),
       media_sp = if (length(x)) mean(x) else NA_real_, sd_sp = if (length(x) > 1) stats::sd(x) else NA_real_)
}

# ANOVA de una numérica entre los grupos de una categórica (con pesos, reescalados al número real de casos).
# Eta = √(suma de cuadrados entre grupos / total): la V de Cramér de las numéricas.
cruces_anova <- function(x, g, w = NULL) {
  vacio <- list(statistic = NA_real_, df = NA_real_, df2 = NA_real_, p = NA_real_, v = NA_real_, marca = "a")
  w <- if (is.null(w)) rep(1, length(x)) else w
  ok <- !is.na(x) & !is.na(g) & w > 0
  x <- x[ok]; g <- droplevels(g[ok]); w <- w[ok]
  if (length(x) < 3 || nlevels(g) < 2) return(vacio)
  w <- w * length(x) / sum(w)
  a <- tryCatch(stats::anova(stats::lm(x ~ g, weights = w)), error = function(e) NULL)
  if (is.null(a) || is.na(a[1, "F value"])) return(vacio)
  list(statistic = a[1, "F value"], df = a[1, "Df"], df2 = a[2, "Df"], p = a[1, "Pr(>F)"],
       v = sqrt(a[1, "Sum Sq"] / sum(a[, "Sum Sq"])), marca = "")
}

# La variable de control: categórica, distinta de las de filas y columnas y sin demasiadas categorías.
cruces_control <- function(d, control, otras, w, orden = "original", finales = TRUE, ordinales = FALSE) {
  if (startsWith(control, "mr:")) stop(t_("Un conjunto de respuesta múltiple no puede ser la variable de control."))
  k <- cruces_variable(d, control, w, orden, finales, ordinales)
  if (k$tipo != "cat") stop(t_("La variable de control tiene que ser categórica. Si es numérica, agrúpala en tramos en el paso Datos."))
  if (control %in% otras) stop(t_("«%s» es la variable de control: quítala de las filas y de las columnas.", k$label))
  n <- nlevels(droplevels(k$f))
  if (!n) stop(t_("Ningún caso tiene dato en la variable de control."))
  if (n > cruces_max_control) stop(t_("La variable de control tiene demasiadas categorías (%s). Agrúpalas antes en el paso Datos.", n))
  k
}

# Una variable preparada (cruces_variable), reducida a los casos `m`
cruces_recortar <- function(v, m) {
  for (k in c("valida", "f", "x")) if (!is.null(v[[k]])) v[[k]] <- v[[k]][m]
  for (k in c("Z", "E")) if (!is.null(v[[k]])) v[[k]] <- v[[k]][m, , drop = FALSE]
  v
}

# Calcula todos los cruces. `filas`: categóricas, conjuntos múltiples («mr:») o numéricas; `columnas`: categóricas o
# conjuntos múltiples. Devuelve las bases de cada columna y, por cada variable de fila, su Total y un cruce con cada
# variable de columna (frecuencias ponderadas _w y sin ponderar _sp; n2: suma de cuadrados de los pesos, para el
# tamaño efectivo; bases de columna, de fila y total; y las pruebas).
# Con `control` (una categórica), además: `control` (variable, etiqueta y categorías) y `grupos`, un cubo por cada
# categoría de control. El cubo principal (el bloque «Todos») y los grupos solo cuentan los casos con dato en la variable
# de control, así que los grupos suman el principal. El orden de las categorías se decide una vez, con todos los casos.
cruces_calcular <- function(d, filas, columnas, weight = NULL, orden = "original", finales = TRUE, ordinales = FALSE,
                            control = NULL, medio = FALSE) {
  filas <- unique(filas[!is.na(filas) & nzchar(filas)])
  columnas <- unique(columnas[!is.na(columnas) & nzchar(columnas)])
  if (!length(filas) || !length(columnas)) stop(t_("Elige al menos una variable en filas y una en columnas."))
  pond <- !is.null(weight) && nzchar(weight)
  w <- weights_of(d, weight)
  vs <- unique(c(filas, columnas))
  V <- stats::setNames(lapply(vs, cruces_variable, d = d, w = w, orden = orden, finales = finales, ordinales = ordinales), vs)
  for (cv in columnas) if (V[[cv]]$tipo == "num") {
    stop(t_("«%s» es numérica: en columnas solo caben variables categóricas o de respuesta múltiple. Agrúpala en categorías en el paso Datos.", V[[cv]]$label))
  }
  if (is.null(control) || !nzchar(control)) return(cruces_cubo(V, filas, columnas, w, pond, weight))

  k <- cruces_control(d, control, c(filas, columnas), w, orden, finales, ordinales)
  recorte <- function(m) cruces_cubo(lapply(V, cruces_recortar, m = m), filas, columnas, w[m], pond, weight)
  con_dato <- !is.na(k$f)
  niveles <- levels(droplevels(k$f))
  cubo <- recorte(con_dato)
  cubo$control <- list(var = control, label = k$label, niveles = niveles)
  cubo$grupos <- lapply(stats::setNames(niveles, niveles), function(l) recorte(con_dato & k$f == l))
  cubo$inter <- cruces_interaccion(cubo, medio)           # las del bloque «Todos»
  cubo
}

# El cálculo de los cruces con las variables ya preparadas (`V`) y los pesos de sus casos.
cruces_cubo <- function(V, filas, columnas, w, pond, weight) {
  n_caso <- length(w)

  cols <- lapply(stats::setNames(columnas, columnas), function(cv) {
    C <- V[[cv]]
    list(var = cv, label = C$label, tipo = C$tipo, niveles = C$niveles, n_w = colSums(C$Z * w), n_sp = colSums(C$Z),
         elig_w = if (!is.null(C$E)) colSums(C$E * w), elig_sp = if (!is.null(C$E)) colSums(C$E))
  })

  # cruce de una variable de fila no numérica con una de columna
  cruzar <- function(R, C) {
    v <- R$valida & C$valida
    Zr <- R$Z[v, , drop = FALSE]; Zc <- C$Z[v, , drop = FALSE]; ww <- w[v]
    prod <- function(p) { m <- crossprod(Zr * p, Zc); dimnames(m) <- list(R$niveles, C$niveles); m }
    suma <- function(Z, p) colSums(Z * p)
    mismas <- identical(R$var, C$var)
    p_w <- if (R$tipo == "cat" && C$tipo == "cat") cruces_prueba(R$f[v], C$f[v], if (pond) ww, mismas)
    res <- list(var = C$var, mismas = mismas,
         n_w = prod(ww), n_sp = prod(1), n2 = prod(ww^2),
         base_col_w = suma(Zc, ww), base_col_sp = suma(Zc, 1), base_col_w2 = suma(Zc, ww^2),
         base_row_w = suma(Zr, ww), base_row_sp = suma(Zr, 1), base_row_w2 = suma(Zr, ww^2),
         base_tot_w = sum(ww), base_tot_sp = sum(v), base_tot_w2 = sum(ww^2),
         prueba_w = p_w,
         prueba_sp = if (pond && !is.null(p_w)) cruces_prueba(R$f[v], C$f[v], NULL, mismas) else p_w)
    # con la base por pregunta, cada casilla tiene las suyas: m_col (casos de la columna que cuentan en la fila),
    # m_row (casos de la fila que cuentan en la columna) y m_tot (los que cuentan en las dos)
    if (!is.null(R$E) || !is.null(C$E)) {
      Er <- if (is.null(R$E)) matrix(1, sum(v), ncol(Zr)) else R$E[v, , drop = FALSE]
      Ec <- if (is.null(C$E)) matrix(1, sum(v), ncol(Zc)) else C$E[v, , drop = FALSE]
      cel <- function(A, B, p) { m <- crossprod(A * p, B); dimnames(m) <- list(R$niveles, C$niveles); m }
      res <- c(res, list(
        m_col_w = cel(Er, Zc, ww), m_col_sp = cel(Er, Zc, 1), m_col_w2 = cel(Er, Zc, ww^2),
        m_row_w = cel(Zr, Ec, ww), m_row_sp = cel(Zr, Ec, 1), m_row_w2 = cel(Zr, Ec, ww^2),
        m_tot_w = cel(Er, Ec, ww), m_tot_sp = cel(Er, Ec, 1), m_tot_w2 = cel(Er, Ec, ww^2),
        elig_col_w = colSums(Ec * ww), elig_col_sp = colSums(Ec)))
    }
    res
  }
  # cruce de una numérica (en filas) con una de columna: resumen en cada columna y ANOVA entre las categorías
  cruzar_num <- function(R, C) {
    v <- R$valida & C$valida
    # cada columna y su «resto» (los casos con dato en las dos variables que no están en ella), para la prueba t
    resumen <- function(m) c(cruces_resumen_num(R$x[m], w[m]), n2 = sum(w[m]^2))
    res <- lapply(seq_along(C$niveles), function(j) resumen(v & C$Z[, j] == 1))
    resto <- lapply(seq_along(C$niveles), function(j) resumen(v & C$Z[, j] == 0 & (if (is.null(C$E)) TRUE else C$E[, j] == 1)))
    tom <- function(campo, de = res) stats::setNames(vapply(de, function(z) z[[campo]], numeric(1)), C$niveles)
    p_w <- if (C$tipo == "cat") cruces_anova(R$x[v], C$f[v], if (pond) w[v])
    list(var = C$var, n_w = tom("n_w"), n_sp = tom("n_sp"), media_w = tom("media_w"), sd_w = tom("sd_w"),
         media_sp = tom("media_sp"), sd_sp = tom("sd_sp"),
         base_col_w = tom("n_w"), base_col_sp = tom("n_sp"), base_col_w2 = tom("n2"),
         resto = stats::setNames(lapply(c("n_w", "n_sp", "n2", "media_w", "sd_w", "media_sp", "sd_sp"), tom, de = resto),
                                 c("n_w", "n_sp", "n2", "media_w", "sd_w", "media_sp", "sd_sp")),
         prueba_w = p_w, prueba_sp = if (pond && !is.null(p_w)) cruces_anova(R$x[v], C$f[v], NULL) else p_w)
  }

  bloques <- lapply(stats::setNames(filas, filas), function(rv) {
    R <- V[[rv]]
    ok <- R$valida
    b <- list(var = rv, label = R$label, tipo = R$tipo, base_w = sum(w[ok]), base_sp = sum(ok))
    if (R$tipo == "num") {
      b$total <- cruces_resumen_num(R$x[ok], w[ok])
      b$cruces <- lapply(stats::setNames(columnas, columnas), function(cv) cruzar_num(R, V[[cv]]))
    } else {
      b$niveles <- R$niveles
      b$total_w <- colSums(R$Z[ok, , drop = FALSE] * w[ok]); b$total_sp <- colSums(R$Z[ok, , drop = FALSE])
      if (!is.null(R$E)) {
        b$elig_w <- colSums(R$E[ok, , drop = FALSE] * w[ok]); b$elig_sp <- colSums(R$E[ok, , drop = FALSE])
      }
      b$cruces <- lapply(stats::setNames(columnas, columnas), function(cv) cruzar(R, V[[cv]]))
    }
    b
  })
  list(filas = bloques, columnas = cols, bases = list(total_w = sum(w), total_sp = n_caso),
       por_opcion = any(vapply(V, function(x) !is.null(x$E), TRUE)), ponderado = pond, weight = if (pond) weight, n_filas = length(filas), n_columnas = length(columnas))
}

# Pruebas t por casilla (para marcar las que difieren) ---------------------------------------------------------
#
# Cada casilla (fila i, columna j) compara el % VERTICAL de la columna j en la fila i con el de una referencia:
#   "resto": las demás columnas juntas (los casos con dato en las dos variables que no están en la columna j).
#            t de dos muestras con la varianza común bajo H0: t = (p_j − p_resto) / √(p(1−p)(1/n_j + 1/n_resto)),
#            con p la proporción de las dos muestras juntas, y gl = n_j + n_resto − 2.
#   "total": la columna Total (todos los casos con dato en la variable de fila), tomada como valor de referencia:
#            t = (p_j − p_total) / √(p_total(1−p_total)/n_j), gl = n_j − 1. Es más conservadora que «resto»: con la
#            misma base, t_total = √(1 − n_j/N) · t_resto (la columna forma parte del total, así que difiere menos de
#            él que del resto; cuanto mayor es la columna, más se nota).
# Con pesos, los tamaños son los efectivos de Kish, (Σw)² / Σw².
# «resto» vale en los dos sentidos (es la prueba de la tabla 2×2 de la casilla; con pesos, solo aproximadamente), pero
# «total» no: en los % horizontales se compara el % de la FILA en la columna j con el % de esa columna en el total de
# casos (cruces_t_filas: la misma cuenta con la tabla traspuesta).
# Devuelve las matrices de t, de p (a dos colas) y de asteriscos: 1 (p < 0,05), 2 (p < 0,01) o 3 (p < 0,001).
# Las bases de cada casilla: los casos de su columna, de su fila y del total. Suelen ser iguales en toda la columna, la
# fila o la tabla; con la base por pregunta de un conjunto, cada casilla tiene las suyas (cr$m_col, m_row y m_tot).
cruces_bases_casilla <- function(cr, pond = FALSE) {
  sfx <- if (pond) "_w" else "_sp"
  k <- dim(cr[[paste0("n", sfx)]])
  toma <- function(matriz, vector, por_columna = FALSE) {
    cr[[matriz]] %||% matrix(cr[[vector]], k[1], k[2], byrow = por_columna)
  }
  col <- toma(paste0("m_col", sfx), paste0("base_col", sfx), TRUE)
  fil <- toma(paste0("m_row", sfx), paste0("base_row", sfx))
  tot <- toma(paste0("m_tot", sfx), paste0("base_tot", sfx))
  # sin ponderar, Σw² = Σw = n
  list(col = col, fil = fil, tot = tot,
       col2 = if (pond) toma("m_col_w2", "base_col_w2", TRUE) else col,
       tot2 = if (pond) toma("m_tot_w2", "base_tot_w2") else tot)
}

# `pref`: el valor de referencia de cada casilla en «total», si no es tot_i / base_r
cruces_t_casillas <- function(cr, tot_i, base_r, pond = FALSE, metodo = "resto", pref = NULL) {
  sfx <- if (pond) "_w" else "_sp"
  n <- cr[[paste0("n", sfx)]]
  B <- cruces_bases_casilla(cr, pond)
  neff_j <- B$col^2 / B$col2
  pj <- n / B$col
  if (identical(metodo, "total")) {
    pref <- pref %||% matrix(tot_i / base_r, nrow(n), ncol(n))
    se <- sqrt(pref * (1 - pref) / neff_j)
    t <- (pj - pref) / se
    df <- neff_j - 1
  } else {
    brest <- B$tot - B$col
    neff_r <- brest^2 / (B$tot2 - B$col2)
    prest <- (B$fil - n) / brest
    ppool <- B$fil / B$tot
    se <- sqrt(ppool * (1 - ppool) * (1 / neff_j + 1 / neff_r))
    t <- (pj - prest) / se
    df <- neff_j + neff_r - 2
  }
  t[!is.finite(t) | !is.finite(df) | df < 1] <- NA_real_
  p <- 2 * stats::pt(-abs(t), df)
  est <- (p < 0.05) + (p < 0.01) + (p < 0.001)
  est[is.na(est)] <- 0
  if (isTRUE(cr$mismas)) est[] <- 0                             # una variable consigo misma: no se compara
  dimnames(t) <- dimnames(p) <- dimnames(est) <- dimnames(n)
  list(t = t, p = p, estrellas = est)
}

# La comparación de los % horizontales con el total: % de la fila i en la columna j frente al % de la columna j.
cruces_t_filas <- function(cr, pond = FALSE) {
  tr <- cr
  for (k in c("n_w", "n_sp", "n2")) tr[[k]] <- t(cr[[k]])
  # con la base por pregunta, la referencia de cada casilla es la parte de su columna entre quienes cuentan en la fila
  pref <- NULL
  if (!is.null(cr$m_tot_w)) {
    for (k in c("_w", "_sp", "_w2")) {
      tr[[paste0("m_col", k)]] <- t(cr[[paste0("m_row", k)]])
      tr[[paste0("m_row", k)]] <- t(cr[[paste0("m_col", k)]])
      tr[[paste0("m_tot", k)]] <- t(cr[[paste0("m_tot", k)]])
    }
    s <- if (pond) "_w" else "_sp"
    pref <- t(cr[[paste0("m_col", s)]] / cr[[paste0("m_tot", s)]])
  }
  for (k in c("_w", "_sp", "_w2")) {
    tr[[paste0("base_col", k)]] <- cr[[paste0("base_row", k)]]
    tr[[paste0("base_row", k)]] <- cr[[paste0("base_col", k)]]
  }
  sfx <- if (pond) "_w" else "_sp"
  lapply(cruces_t_casillas(tr, cr[[paste0("base_col", sfx)]], cr[[paste0("base_tot", sfx)]], pond, "total", pref), t)
}

# «% sobre el total»: residuos ajustados de Haberman (los de netCoin). Cuánto se aparta la casilla de lo esperado si las
# dos variables no estuvieran asociadas, en errores típicos: d = (p_ij − p_i p_j) / √(p_i p_j (1−p_i)(1−p_j) / n).
# Es el estadístico de la tabla 2×2 de la casilla (√n por φ), simétrico en filas y columnas: sin pesos coincide con la t de
# «resto». p a dos colas, con la t de n − 2 grados de libertad (netCoin usa una cola: solo busca las positivas). Con pesos,
# proporciones ponderadas y el tamaño efectivo de Kish de los casos del cruce, para que siga siendo simétrico.
cruces_haberman <- function(cr, pond = FALSE) {
  sfx <- if (pond) "_w" else "_sp"
  n <- cr[[paste0("n", sfx)]]
  B <- cruces_bases_casilla(cr, pond)
  neff <- if (pond) B$tot^2 / B$tot2 else B$tot
  pf <- B$fil / B$tot
  pc <- B$col / B$tot
  d <- (n / B$tot - pf * pc) / sqrt(pf * (1 - pf) * pc * (1 - pc) / neff)
  d[!is.finite(d) | !is.finite(neff) | neff <= 2] <- NA_real_
  p <- 2 * stats::pt(-abs(d), pmax(neff - 2, 1))
  est <- (p < 0.05) + (p < 0.01) + (p < 0.001)
  est[is.na(est)] <- 0
  if (isTRUE(cr$mismas)) est[] <- 0                             # una variable consigo misma: no se compara
  dimnames(d) <- dimnames(p) <- dimnames(est) <- dimnames(n)
  list(t = d, p = p, estrellas = est)
}

# La misma comparación para una numérica: la MEDIA de cada columna frente a la de referencia.
#   "resto": t de dos muestras con varianza común, t = (m_j − m_resto) / √(s²(1/n_j + 1/n_resto)), gl = n_j + n_resto − 2.
#   "total": la media de la columna Total, tomada como valor de referencia (con su desviación típica):
#            t = (m_j − m_total) / (s_total / √n_j), gl = n_j − 1.
# Con pesos, medias y desviaciones ponderadas y tamaños efectivos de Kish. Hacen falta al menos dos casos en la columna
# (y, en «resto», otros dos fuera de ella). Devuelve t, p y asteriscos (0 a 3) de cada columna.
cruces_t_medias <- function(cr, total, pond = FALSE, metodo = "resto") {
  sfx <- if (pond) "_w" else "_sp"
  neff <- function(z) if (pond) z$n_w^2 / z$n2 else z$n_sp
  col <- list(n_w = cr$n_w, n_sp = cr$n_sp, n2 = cr$base_col_w2)
  nj <- neff(col); mj <- cr[[paste0("media", sfx)]]; sj <- cr[[paste0("sd", sfx)]]
  if (identical(metodo, "total")) {
    mref <- total[[paste0("media", sfx)]]
    se <- total[[paste0("sd", sfx)]] / sqrt(nj)
    df <- nj - 1
  } else {
    nr <- neff(cr$resto); mref <- cr$resto[[paste0("media", sfx)]]; sr <- cr$resto[[paste0("sd", sfx)]]
    df <- nj + nr - 2
    se <- sqrt(((nj - 1) * sj^2 + (nr - 1) * sr^2) / df * (1 / nj + 1 / nr))
  }
  t <- (mj - mref) / se
  t[!is.finite(t) | !is.finite(df) | df < 1 | !is.finite(sj) | se <= 1e-12 * abs(mref)] <- NA_real_
  p <- 2 * stats::pt(-abs(t), df)
  est <- (p < 0.05) + (p < 0.01) + (p < 0.001)
  est[is.na(est)] <- 0
  list(t = t, p = p, estrellas = est)
}

# Test de interacción (con variable de control) ----------------------------------------------------------------
#
# ¿La relación entre la variable de las filas y la de las columnas es igual en todas las categorías de control? Sale
# solo en el bloque «Todos», en lugar de la prueba de dos variables.
#   Categóricas: modelo loglineal sin la interacción de las tres variables, [FC][FK][CK], y χ² de Pearson entre las
#       frecuencias observadas y las del modelo. Global: la tabla F × C × K. Por casilla: la tabla 2 × 2 × K (su fila
#       frente a las demás y su columna frente a las demás). Comparar en «Todos» lo observado con lo esperado del modelo
#       global no serviría: el modelo reproduce exactamente esos totales.
#   Numéricas: la interacción columna × control del análisis de varianza, global y de cada columna frente al resto.
#   Conjuntos de respuesta múltiple: solo por casilla (sus opciones no son excluyentes).
# Con pesos, cada categoría de control entra con su tamaño efectivo (Kish), como en las pruebas de las casillas.
# `medio` (opción de la pantalla): antes de las pruebas de las categóricas, suma 0,5 a las casillas vacías.

cruces_int_vacio <- list(statistic = NA_real_, df = NA_real_, df2 = NA_real_, p = NA_real_, marca = "a", min_esperada = 0)

# `t`: frecuencias de filas × columnas × categorías de control
cruces_int_tabla <- function(t, medio = FALSE) {
  t[!is.finite(t) | t < 0] <- 0
  hay <- lapply(1:3, function(m) which(apply(t, m, sum) > 0))
  t <- t[hay[[1]], hay[[2]], hay[[3]], drop = FALSE]
  if (any(dim(t) < 2)) return(cruces_int_vacio)
  if (medio) t[t == 0] <- 0.5                      # después de quitar las categorías sin ningún caso: esas no se inventan
  dimnames(t) <- NULL
  e <- tryCatch(suppressWarnings(stats::loglin(t, list(c(1, 2), c(1, 3), c(2, 3)), fit = TRUE, print = FALSE,
                                               eps = 1e-6, iter = 500))$fit, error = function(err) NULL)
  if (is.null(e)) return(cruces_int_vacio)
  con <- e > 1e-8
  df <- prod(dim(t) - 1)
  if (!all(con)) {                                      # con márgenes vacíos hay menos casillas y menos parámetros
    g <- as.data.frame(lapply(stats::setNames(data.frame(arrayInd(seq_along(e), dim(t))), c("f", "c", "k")), factor))
    df <- sum(con) - qr(stats::model.matrix(~ (f + c + k)^2, g)[as.vector(con), , drop = FALSE])$rank
  }
  if (df < 1) return(cruces_int_vacio)
  x2 <- sum((t[con] - e[con])^2 / e[con])
  list(statistic = x2, df = df, df2 = NA_real_, p = stats::pchisq(x2, df, lower.tail = FALSE),
       marca = paste(c(if (min(e) < 1) "c", if (mean(e < 5) > 0.2) "d"), collapse = ","), min_esperada = min(e))
}

# `n`, `m`, `s`: casos (efectivos), media y desviación típica de cada columna (filas) y categoría de control (columnas)
cruces_int_medias <- function(n, m, s) {
  con <- is.finite(n) & n > 0 & is.finite(m)
  if (!any(con)) return(cruces_int_vacio)
  d <- data.frame(c = factor(base::row(n)[con]), k = factor(base::col(n)[con]), m = m[con], n = n[con])
  if (nlevels(d$c) < 2 || nlevels(d$k) < 2) return(cruces_int_vacio)
  dentro <- sum(((n - 1) * s^2)[con & n > 1 & is.finite(s)])            # variación dentro de las casillas
  a <- stats::lm(m ~ c + k, data = d, weights = n)                      # el modelo sin interacción, sobre las medias
  df1 <- nrow(d) - a$rank; df2 <- sum(d$n) - nrow(d)
  if (df1 < 1 || df2 < 1 || dentro <= 0) return(cruces_int_vacio)
  est <- (sum(d$n * stats::residuals(a)^2) / df1) / (dentro / df2)
  list(statistic = est, df = df1, df2 = df2, p = stats::pf(est, df1, df2, lower.tail = FALSE), marca = "", min_esperada = Inf)
}

# Asteriscos (0 a 3) de la prueba de una casilla. Con alguna frecuencia esperada menor que 1 no se marca: el χ² no vale.
cruces_int_marca <- function(z) {
  if (is.na(z$p) || z$min_esperada < 1) return(0L)
  as.integer((z$p < 0.05) + (z$p < 0.01) + (z$p < 0.001))
}

# Las dos pruebas de una variable de fila categórica (o conjunto) con una de columna. `capas`: su cruce en cada
# categoría de control. `global`: si se puede hacer la de toda la tabla.
cruces_int_cat <- function(capas, pond = FALSE, global = TRUE, medio = FALSE) {
  sfx <- if (pond) "_w" else "_sp"
  n <- lapply(capas, function(cr) cr[[paste0("n", sfx)]])
  k <- dim(n[[1]])
  todo <- if (global) {
    t <- array(0, c(k, length(capas)))
    for (l in seq_along(capas)) {
      cr <- capas[[l]]
      escala <- if (pond) cr$base_tot_w / cr$base_tot_w2 else 1          # Σw / Σw²: la categoría pasa a su tamaño efectivo
      t[, , l] <- n[[l]] * if (is.finite(escala)) escala else 0
    }
    cruces_int_tabla(t, medio)
  }
  B <- lapply(capas, cruces_bases_casilla, pond = pond)
  cel <- matrix(0L, k[1], k[2], dimnames = dimnames(n[[1]]))
  if (!isTRUE(capas[[1]]$mismas)) for (i in seq_len(k[1])) for (j in seq_len(k[2])) {
    t <- vapply(seq_along(capas), function(l) {
      a <- n[[l]][i, j]; fil <- B[[l]]$fil[i, j]; col <- B[[l]]$col[i, j]; tot <- B[[l]]$tot[i, j]
      escala <- if (pond) tot / B[[l]]$tot2[i, j] else 1
      c(a, col - a, fil - a, tot - fil - col + a) * if (is.finite(escala)) escala else 0
    }, numeric(4))
    cel[i, j] <- cruces_int_marca(cruces_int_tabla(array(round(t, 8), c(2, 2, length(capas))), medio))
  }
  list(global = todo, cel = cel)
}

# Lo mismo para una numérica en filas: la interacción del análisis de varianza
cruces_int_num <- function(capas, pond = FALSE, global = TRUE) {
  sfx <- if (pond) "_w" else "_sp"
  J <- length(capas[[1]]$n_sp)
  de <- function(f) matrix(unlist(lapply(capas, f), use.names = FALSE), ncol = length(capas))
  n <- de(function(cr) if (pond) cr$n_w^2 / cr$base_col_w2 else cr$n_sp)
  m <- de(function(cr) cr[[paste0("media", sfx)]]); s <- de(function(cr) cr[[paste0("sd", sfx)]])
  nr <- de(function(cr) if (pond) cr$resto$n_w^2 / cr$resto$n2 else cr$resto$n_sp)
  mr <- de(function(cr) cr$resto[[paste0("media", sfx)]]); sr <- de(function(cr) cr$resto[[paste0("sd", sfx)]])
  cel <- vapply(seq_len(J), function(j) {
    cruces_int_marca(cruces_int_medias(rbind(n[j, ], nr[j, ]), rbind(m[j, ], mr[j, ]), rbind(s[j, ], sr[j, ])))
  }, 0L)
  list(global = if (global) cruces_int_medias(n, m, s), cel = cel)
}

# Las pruebas de interacción de cada variable de fila con cada una de columna, ponderadas (`w`) y sin ponderar (`sp`)
cruces_interaccion <- function(cubo, medio = FALSE) {
  res <- lapply(stats::setNames(nm = names(cubo$filas)), function(rv) {
    tipo <- cubo$filas[[rv]]$tipo
    lapply(stats::setNames(nm = names(cubo$columnas)), function(cv) {
      capas <- lapply(cubo$grupos, function(g) g$filas[[rv]]$cruces[[cv]])
      global <- tipo != "mr" && cubo$columnas[[cv]]$tipo != "mr" && !isTRUE(capas[[1]]$mismas)
      uno <- function(pond) if (tipo == "num") cruces_int_num(capas, pond, global) else cruces_int_cat(capas, pond, global, medio)
      list(w = if (cubo$ponderado) uno(TRUE), sp = uno(FALSE))
    })
  })
  list(control = cubo$control$label, medio = medio, pruebas = res)
}

# Con qué se compara cada casilla para marcar las que difieren
cruces_asteriscos <- c("Con el resto de las columnas" = "resto", "Con el total" = "total", "No marcar" = "no")

# Qué se puede ver de un cruce (estadístico de las casillas)
cruces_estadisticos <- c(pct_col = "% verticales (por columna)", pct_row = "% horizontales (por fila)",
                         pct_tot = "% sobre el total", n = "Frecuencias")
# Las vistas en las que las marcas pueden ser asteriscos; en las frecuencias van siempre en cursiva
cruces_vistas_ast <- c("pct_col", "pct_row", "pct_tot")

# Texto de la significación: «0,006*», con la marca de aviso detrás («0,006*,d»). Por debajo de 0,001, «< 0,001*» (nunca
# «0,000»). Sin cálculo, «.a».
cruces_sig_txt <- function(p, marca = "") {
  if (is.na(p)) return(paste0(".", marca))
  paste0(if (p < 0.001) "< 0,001" else fmt_num(p, 3), if (p < 0.05) "*", if (nzchar(marca)) paste0(",", marca))
}

# La estructura de una tabla amplia, con los valores SIN formatear (para la pantalla y para el Excel): cada fila lleva su
# etiqueta, sus valores (números, o texto en las de significación), su formato y su papel. Variables de columna elegidas
# en `cols` (por defecto todas). Ver cruces_tabla para el significado de los argumentos.
#   formatos: int (frecuencia), pct (fracción, se ve como %), dec (2 decimales), stat (como dec, vacío si no hay), stat3
#   (3 decimales, vacío si no hay) y txt (texto tal cual)
cruces_estructura <- function(cubo, estadistico = "pct_col", ponderado = cubo$ponderado, cols = NULL, pruebas = NULL,
                              mostrar = NULL, asteriscos = "resto", simbolos = NULL, compacta = FALSE, todos = "no",
                              con_base = NULL, inter = NULL) {
  if (!is.null(cubo$control)) {
    return(cruces_estructura_control(cubo, todos, estadistico = estadistico, ponderado = ponderado, cols = cols,
                                     pruebas = pruebas, mostrar = mostrar, asteriscos = asteriscos, simbolos = simbolos,
                                     compacta = compacta))
  }
  # pruebas de interacción (solo las tiene el cubo de «Todos»): «solo», la tabla es ese bloque y las lleva en lugar de
  # las de dos variables; dentro de la tabla con los bloques de control, «todos» es ese bloque y «vacia» los demás, que
  # dejan sus filas en blanco (todos los bloques tienen las mismas filas)
  if (is.null(inter)) inter <- if (is.null(cubo$inter)) "no" else "solo"
  dos <- inter %in% c("no", "vacia")                     # ¿lleva aquí las pruebas y marcas de dos variables?
  de_inter <- inter %in% c("todos", "solo")
  if (is.null(con_base)) con_base <- cruces_con_base(cubo)       # variables de fila que llevan sus propias bases
  if (is.null(simbolos)) simbolos <- cruces_vistas_ast           # character(0): en ninguna vista (van en cursiva)
  estadistico <- match.arg(estadistico, names(cruces_estadisticos))
  # en las frecuencias, los casos de una variable de fila salen dos veces (su base y su fila de total); `compacta` (el
  # Excel) los pone una sola vez, en la línea de su nombre
  compacta <- compacta && estadistico == "n"
  pond <- isTRUE(ponderado) && cubo$ponderado
  # character(0), ninguna marcada en la pantalla: la tabla se queda con el Total (hasta que se marque otra)
  pedidas <- length(cols)
  cols <- if (is.null(cols)) names(cubo$columnas) else intersect(names(cubo$columnas), cols)
  if (!length(cols) && pedidas) stop(t_("Elige al menos una variable de columna para mostrar."))
  pruebas <- pruebas %||% (estadistico == "pct_col")
  if (is.null(mostrar)) mostrar <- c("chi", "sig", "v")        # qué filas de la prueba: estadístico (χ² o F), significación, tamaño del efecto (character(0): ninguna)
  sfx <- function(p) if (p) "_w" else "_sp"
  g <- function(x, nombre) x[[paste0(nombre, sfx(pond))]]
  fmt_cel <- if (estadistico == "n") "int" else "pct"
  de_cols <- function(crs, nombre) unlist(lapply(crs, function(cr) g(cr, nombre)), use.names = FALSE)

  # columnas de la tabla: Total, y las categorías de cada variable de columna
  nombres <- c("Total", unlist(lapply(cols, function(cv) cubo$columnas[[cv]]$niveles), use.names = FALSE))
  tam <- vapply(cols, function(cv) length(cubo$columnas[[cv]]$niveles), 1L)
  ini <- 3L + c(0L, cumsum(tam))[seq_along(tam)]            # primera columna de cada variable (la 1 es la de las categorías, la 2 el Total)
  fin <- ini + tam - 1L
  cab_sup <- data.frame(texto = c("", vapply(cols, function(cv) cubo$columnas[[cv]]$label, "")),
                        desde = c(2L, ini), hasta = c(2L, fin), stringsAsFactors = FALSE)
  nc <- length(nombres)

  filas <- list()
  # `fmt_tot`: formato del primer valor (el Total) si es distinto del de las demás columnas
  nueva <- function(etiqueta, valores, rol, fmt, estrellas = NULL, fmt_tot = NULL, dagas = NULL) {
    filas[[length(filas) + 1]] <<- list(etiqueta = etiqueta, valores = valores, rol = rol, fmt = fmt, estrellas = estrellas,
                                        fmt_tot = fmt_tot, dagas = dagas)
  }
  # % horizontales: la columna Total lleva las frecuencias (el 100% de cada fila no dice nada) y las filas de bases
  # (la primera fila) llevan los % horizontales: cómo se reparten los casos entre las columnas
  horiz <- estadistico == "pct_row"

  # filas de bases: una por tipo (ponderada y/o sin ponderar), con el valor del Total y el de cada columna
  # `v_elig_fun`: en los % horizontales, sobre cuántos casos va cada columna si no es sobre todos (base por pregunta)
  base_filas <- function(etq, v_tot, v_cols_fun, v_elig_fun) {
    for (p in if (pond) c(TRUE, FALSE) else FALSE) {
      vt <- v_tot(p); vc <- unlist(lapply(cols, function(cv) v_cols_fun(cv, p)), use.names = FALSE)
      etiq <- paste0(etq, if (pond && !p) t_(" (sin ponderar)"))
      if (horiz) {
        den <- unlist(lapply(cols, function(cv) v_elig_fun(cv, p) %||% rep(vt, length(cubo$columnas[[cv]]$niveles))), use.names = FALSE)
        nueva(etiq, c(vt, vc / den), "base", "pct", fmt_tot = "int")
      } else nueva(etiq, c(vt, vc), "base", "int")
    }
  }
  # las filas de la prueba (valor en la primera columna de cada variable de columna; vacío si no hay prueba)
  fila_prueba <- function(etiqueta, rol, pr, f, fmt) {
    txt <- fmt == "txt"
    v <- if (txt) rep("", nc) else rep(NA_real_, nc)
    v[ini - 1L] <- vapply(pr, function(z) if (is.null(z)) (if (txt) "" else NA_real_) else f(z), if (txt) "" else 0)
    nueva(etiqueta, v, rol, fmt)
  }
  # la prueba de interacción: su estadístico o su significación, y las marcas de las casillas de una variable de fila
  interaccion <- function(rv, cv) cubo$inter$pruebas[[rv]][[cv]][[if (pond) "w" else "sp"]]
  filas_inter <- function(rv, nombre) {
    pr <- if (de_inter) lapply(cols, function(cv) interaccion(rv, cv)$global) else vector("list", length(cols))
    if ("chi" %in% mostrar) fila_prueba(t_("%s de interacción", nombre), "chi", pr, statistic, "stat")
    if ("sig" %in% mostrar) fila_prueba(t_("Sig. de la interacción"), "sig", pr, sig, "txt")
  }
  statistic <- function(z) as.numeric(z$statistic)
  sig <- function(z) cruces_sig_txt(z$p, z$marca)
  efecto <- function(z) as.numeric(z$v)

  base_filas(if (horiz) t_("Todos los casos") else t_("Casos"), function(p) if (p) cubo$bases$total_w else cubo$bases$total_sp,
             function(cv, p) cubo$columnas[[cv]][[paste0("n", sfx(p))]],
             function(cv, p) cubo$columnas[[cv]][[paste0("elig", sfx(p))]])

  for (b in cubo$filas) {
    if (b$tipo == "num" && !estadistico %in% c("pct_col", "n")) next      # una media no es un porcentaje
    crs <- b$cruces[cols]
    if (compacta) {
      nueva(b$label, c(g(b, "base"), de_cols(crs, "base_col")), "cab", "int")
    } else {
      nueva(b$label, rep("", nc), "cab", "txt")
      # base propia de la variable de fila, solo si no son todos los casos (pregunta con filtro)
      if (b$var %in% con_base) {
        base_filas(t_("Base de esta variable"), function(p) b[[paste0("base", sfx(p))]],
                   function(cv, p) b$cruces[[cv]][[paste0("base_col", sfx(p))]],
                   function(cv, p) b$cruces[[cv]][[paste0("elig_col", sfx(p))]])
      }
    }
    pr <- if (dos) lapply(crs, function(cr) g(cr, "prueba")) else vector("list", length(crs))
    # los conjuntos múltiples no llevan χ²: las filas de la prueba salen según el tipo, igual en todos los bloques
    hay_prueba <- pruebas && any(vapply(cubo$columnas[cols], function(x) x$tipo != "mr", TRUE))
    hay_dos <- hay_prueba && inter != "solo"
    hay_inter <- hay_prueba && inter != "no"

    if (b$tipo == "num") {
      tot <- b$total
      if (estadistico == "n") {
        if (!compacta) nueva(t_("Casos con dato"), c(g(tot, "n"), de_cols(crs, "n")), "total", "int")
        next
      }
      nueva(t_("Media"), c(g(tot, "media"), de_cols(crs, "media")), "media", "dec",
            estrellas = if (dos && !identical(asteriscos, "no")) {
              c(0, unlist(lapply(crs, function(cr) con_signo(cruces_t_medias(cr, tot, pond, asteriscos))), use.names = FALSE))
            },
            dagas = if (de_inter && !identical(asteriscos, "no")) {
              c(0L, unlist(lapply(cols, function(cv) interaccion(b$var, cv)$cel), use.names = FALSE))
            })
      nueva(t_("Desv. típica"), c(g(tot, "sd"), de_cols(crs, "sd")), "desv", "dec")
      if (hay_dos) {
        if ("chi" %in% mostrar) fila_prueba(t_("F (ANOVA)"), "chi", pr, statistic, "stat")
        if ("sig" %in% mostrar) fila_prueba(t_("Sig."), "sig", pr, sig, "txt")
        if ("v" %in% mostrar) fila_prueba(t_("Eta"), "v", pr, efecto, "stat3")
      }
      if (hay_inter) filas_inter(b$var, "F")
      next
    }

    tot <- g(b, "total"); btot <- g(b, "base")
    bfila <- g(b, "elig") %||% btot                   # casos que cuentan en cada opción de la fila
    pm <- lapply(crs, function(cr) {
      m <- g(cr, "n")
      switch(estadistico, n = m,
             pct_col = if (is.null(g(cr, "m_col"))) sweep(m, 2, g(cr, "base_col"), "/") else m / g(cr, "m_col"),
             pct_row = if (is.null(g(cr, "m_row"))) sweep(m, 1, g(cr, "base_row"), "/") else m / g(cr, "m_row"),
             m / (g(cr, "m_tot") %||% g(cr, "base_tot")))
    })
    ptot <- switch(estadistico, n = tot, pct_col = tot / bfila, pct_row = tot / tot, tot / bfila)
    # casillas que difieren de la referencia. «Sobre el total», residuos de Haberman sea cual sea la elegida. En las demás
    # vistas: con «resto», las mismas casillas (es el mismo estadístico); con «total», cada una compara su propio porcentaje
    # (vertical u horizontal), y en las frecuencias no se marca nada
    total <- identical(asteriscos, "total")
    ast <- if (dos && !identical(asteriscos, "no") && !(total && estadistico == "n")) {
      lapply(crs, cruces_marcas_casillas, estadistico = estadistico, asteriscos = asteriscos, tot = tot, bfila = bfila, pond = pond)
    }
    daga <- if (de_inter && !identical(asteriscos, "no")) lapply(cols, function(cv) interaccion(b$var, cv)$cel)
    for (i in seq_along(b$niveles)) {
      nueva(b$niveles[i], c(if (horiz) tot[i] else ptot[i], unlist(lapply(pm, function(m) m[i, ]), use.names = FALSE)), "dato", fmt_cel,
            estrellas = if (!is.null(ast)) c(0, unlist(lapply(ast, function(m) m[i, ]), use.names = FALSE)),
            fmt_tot = if (horiz) "int",
            dagas = if (!is.null(daga)) c(0L, unlist(lapply(daga, function(m) m[i, ]), use.names = FALSE)))
    }
    # fila de total: los casos de cada columna (o su distribución). Con múltiples, solo en frecuencias
    if (!compacta && estadistico != "pct_col" && (b$tipo == "cat" || estadistico == "n")) {
      bc <- unlist(lapply(crs, function(cr) {
        g(cr, "base_col") / if (estadistico == "n") 1 else g(cr, "elig_col") %||% g(cr, "base_tot")
      }), use.names = FALSE)
      nueva(if (b$tipo == "cat") "Total" else t_("Casos (n)"), c(if (estadistico %in% c("n", "pct_row")) btot else 1, bc), "total", fmt_cel,
            fmt_tot = if (horiz) "int")
    }
    if (hay_dos && b$tipo == "cat") {
      if ("chi" %in% mostrar) fila_prueba("χ²", "chi", pr, statistic, "stat")
      if ("sig" %in% mostrar) fila_prueba(t_("Sig."), "sig", pr, sig, "txt")
      if ("v" %in% mostrar) fila_prueba(t_("V de Cramér"), "v", pr, efecto, "stat3")
    }
    if (hay_inter && b$tipo == "cat") filas_inter(b$var, "χ²")
  }
  list(filas = filas, nombres = nombres, cab_superior = cab_sup, col_vars = c("", rep(cols, tam)),   # de qué variable es cada valor
       estadistico = estadistico, ponderado = pond,
       asteriscos = asteriscos, con_ast = estadistico %in% simbolos, tot_cols = 1L,   # tot_cols: qué valores son un Total
       control_inter = cubo$inter$control)
}

# Variables de fila cuya base no son todos los casos (preguntas con filtro): llevan sus propias filas de bases.
cruces_con_base <- function(cubo) {
  propia <- vapply(cubo$filas, function(b) {
    abs(b$base_w - cubo$bases$total_w) > 1e-8 || abs(b$base_sp - cubo$bases$total_sp) > 1e-8
  }, TRUE)
  names(cubo$filas)[propia]
}

# Con variable de control: la estructura de cada categoría una al lado de otra (el control abarca a las columnas) y,
# si se pide, la de todos los casos a la izquierda o a la derecha (`todos`: «no», «izq», «der»). Cada bloque es la tabla
# de sus casos, con su columna Total. Añade `cab_control`, los tramos de la cabecera de más arriba.
cruces_estructura_control <- function(cubo, todos = "no", ...) {
  todos <- match.arg(todos, c("no", "izq", "der"))
  bloques <- cubo$grupos
  names(bloques) <- paste0(cubo$control$label, ": ", cubo$control$niveles)
  if (todos != "no") {
    entero <- cubo
    entero$control <- entero$grupos <- NULL
    bloques <- if (todos == "izq") c(list(Todos = entero), bloques) else c(bloques, list(Todos = entero))
  }
  # las mismas filas en todos los bloques: las bases propias de una variable salen en todos si hacen falta en alguno
  con_base <- as.character(unique(unlist(lapply(bloques, cruces_con_base))))
  papel <- if (todos == "no" || is.null(cubo$inter)) rep("no", length(bloques))
           else ifelse(names(bloques) == "Todos", "todos", "vacia")
  es <- Map(function(b, p) cruces_estructura(b, ..., con_base = con_base, inter = p), bloques, papel)

  ancho <- unname(vapply(es, function(e) length(e$nombres), 1L))
  ini <- cumsum(c(0L, ancho))[seq_along(ancho)]               # valores que hay antes de cada bloque
  filas <- lapply(seq_along(es[[1]]$filas), function(i) {
    partes <- lapply(es, function(e) e$filas[[i]])
    f <- partes[[1]]
    f$valores <- unlist(lapply(partes, function(p) p$valores), use.names = FALSE)
    for (marca in c("estrellas", "dagas")) {
      if (!all(vapply(partes, function(p) is.null(p[[marca]]), TRUE))) {
        f[[marca]] <- unlist(lapply(partes, function(p) p[[marca]] %||% numeric(length(p$valores))), use.names = FALSE)
      }
    }
    f
  })
  sup <- do.call(rbind, lapply(seq_along(es), function(k) {
    s <- es[[k]]$cab_superior
    s$desde <- s$desde + ini[k]; s$hasta <- s$hasta + ini[k]
    s
  }))
  rownames(sup) <- NULL
  e <- es[[1]]
  e$filas <- filas
  e$nombres <- unlist(lapply(es, function(x) x$nombres), use.names = FALSE)
  e$cab_superior <- sup
  e$col_vars <- unlist(lapply(es, function(x) x$col_vars), use.names = FALSE)
  e$cab_control <- data.frame(texto = names(es), desde = 2L + ini, hasta = 1L + ini + ancho, stringsAsFactors = FALSE)
  e$tot_cols <- 1L + ini
  e$fija_total <- todos == "izq"          # en el Excel, el primer Total solo se inmoviliza si es el de todos los casos
  if (todos != "no") e$control_inter <- cubo$inter$control
  e
}

# Asteriscos con signo: positivos si la casilla está por encima de la referencia y negativos si está por debajo.
con_signo <- function(r) {
  s <- r$estrellas * sign(r$t)
  s[is.na(s)] <- 0
  s
}

# Las marcas (asteriscos con signo) de las casillas de un cruce. «Sobre el total», residuos de Haberman sea cual sea la
# referencia; en las demás vistas, cada casilla frente al «resto» o al «total» (con el total, los % horizontales van por filas).
cruces_marcas_casillas <- function(cr, estadistico, asteriscos, tot, bfila, pond) {
  con_signo(if (estadistico == "pct_tot") cruces_haberman(cr, pond)
            else if (identical(asteriscos, "total") && estadistico == "pct_row") cruces_t_filas(cr, pond)
            else cruces_t_casillas(cr, tot, bfila, pond, asteriscos))
}

# Con qué se ha comparado cada casilla, para decirlo en la nota y al pasar el ratón
cruces_sig_texto <- function(estadistico, asteriscos) {
  if (identical(estadistico, "pct_tot")) t_("de lo esperado sin asociación")
  else if (identical(asteriscos, "total")) t_("del total") else t_("del resto de las columnas")
}

# Anota las marcas en una tabla de una variable por otra (las de «Dos variables» con una sola a cada lado), como las de las
# tablas amplias. `m`: asteriscos con signo (−3 a 3) de las casillas `filas` × `columnas` de `tab`.
marcar_tabla <- function(tab, m, filas, columnas, estadistico, asteriscos, simbolos = NULL, texto = NULL) {
  m <- matrix(as.integer(m), length(filas), length(columnas))
  if (!any(m != 0)) return(tab)
  sig <- matrix(0L, nrow(tab), ncol(tab))
  sig[filas, columnas] <- m
  con_ast <- estadistico %in% (if (is.null(simbolos)) cruces_vistas_ast else simbolos)   # character(0): en ninguna
  if (con_ast) {
    for (j in columnas) tab[[j]] <- paste0(tab[[j]], strrep("*", abs(sig[, j])))
    attr(tab, "col_ast") <- seq_along(tab) %in% columnas
  }
  attr(tab, "sig_celdas") <- sig
  attr(tab, "sig_texto") <- texto %||% cruces_sig_texto(estadistico, asteriscos)
  attr(tab, "sig_ast") <- con_ast
  tab
}

# Columnas propias para las marcas -------------------------------------------------------------------------------
# Con asteriscos (o las cruces de la interacción), cada columna que puede llevarlos se dibuja en dos: el número, alineado
# a la derecha, y pegada a él la de las marcas, alineada a la izquierda (como en el Excel); el título abarca las dos. En los
# datos de la tabla siguen juntos («51,2%**»): solo se parten al dibujarla.

# Cuáles se parten: las que pueden llevar marcas (attr "col_ast"), tengan o no alguna; los resultados guardados antes no
# lo dicen, y son las que tienen alguna.
columnas_marcadas <- function(tab) {
  marcas <- compact(list(attr(tab, "sig_celdas", exact = TRUE), attr(tab, "inter_celdas", exact = TRUE)))
  if (!isTRUE(attr(tab, "sig_ast", exact = TRUE)) || !length(marcas)) return(integer())
  cols <- attr(tab, "col_ast", exact = TRUE) %||% Reduce(`|`, lapply(marcas, function(m) colSums(m != 0) > 0))
  which(unname(cols))
}

# El texto de una casilla sin las marcas que lleva detrás
sin_marcas <- function(v) sub("([*]+|†+)$", "", v)

# La tabla con esas columnas ya partidas, para las exportaciones (flextable y Excel). La de las marcas repite el nombre de la
# suya; attr "col_marcas" las señala. Sin columnas que partir, la tabla tal cual.
tabla_desdoblada <- function(tab) {
  marc <- columnas_marcadas(tab)
  if (!length(marc)) return(tab)
  a <- function(n) attr(tab, n, exact = TRUE)
  ancho <- 1L + seq_along(tab) %in% marc
  origen <- rep(seq_along(tab), ancho)                         # de qué columna sale cada una
  de_marcas <- duplicated(origen)
  ini <- cumsum(c(1L, ancho[-length(ancho)]))                  # dónde empieza ahora cada columna
  marcas <- matrix("", nrow(tab), ncol(tab))
  for (n in c("sig_celdas", "inter_celdas")) if (!is.null(m <- a(n))) {
    marcas[m != 0] <- strrep(if (n == "sig_celdas") "*" else "†", abs(m[m != 0]))
  }
  cols <- lapply(seq_along(origen), function(k) {
    j <- origen[k]
    if (de_marcas[k]) return(marcas[, j])
    v <- as.character(tab[[j]])
    ifelse(marcas[, j] != "", sin_marcas(v), v)
  })
  out <- as.data.frame(stats::setNames(cols, paste0("c", seq_along(cols))), stringsAsFactors = FALSE)
  names(out) <- names(tab)[origen]
  tramos <- function(t) {
    if (is.null(t)) return(NULL)
    t$hasta <- ini[t$hasta] + ancho[t$hasta] - 1L
    t$desde <- ini[t$desde]
    t
  }
  attr(out, "cab_superior") <- tramos(a("cab_superior"))
  attr(out, "cab_control") <- tramos(a("cab_control"))
  for (n in c("cabeceras", "roles", "sig_ast", "cifras")) attr(out, n) <- a(n)
  for (n in c("sig_celdas", "inter_celdas")) if (!is.null(a(n))) {
    m <- a(n)[, origen, drop = FALSE]; m[, !de_marcas] <- 0L
    attr(out, n) <- m
  }
  attr(out, "col_marcas") <- de_marcas
  out
}

# Colores de los asteriscos (naranja y azul: se distinguen con los daltonismos más comunes).
cruces_colores <- c(arriba = "#B45309", abajo = "#0B63B0")
cruces_color_inter <- "#6D28D9"                  # las cruces de la interacción: no tienen dirección

# Los valores de una fila como se ven en pantalla
cruces_formatear <- function(v, fmt) {
  switch(fmt,
    int = ifelse(is.finite(v), fmt_int(round(v)), "–"),
    pct = ifelse(is.finite(v), fmt_pct(v), "–"),
    dec = ifelse(is.finite(v), fmt_num(v), "–"),
    stat = ifelse(is.finite(v), fmt_num(v), ""),
    stat3 = ifelse(is.finite(v), fmt_num(v, 3), ""),
    as.character(v))
}

# La tabla que se ve (data.frame de texto) de un estadístico, con y sin ponderar, y con las variables de
# columna elegidas (`cols`, por defecto todas). Lleva:
#   attr "cabeceras": filas que encabezan un bloque (el nombre de la variable de fila), como en la tabla conjunta
#   attr "cab_superior": tramos de la cabecera de arriba (texto, desde, hasta: columnas de la tabla); el texto
#                        vacío de «Total» indica que se combina hacia abajo con su nombre
#   attr "roles": papel de cada fila (base, cab, dato, total, media, desv, chi, sig, v)
#   attr "cab_control": solo con variable de control, los tramos de la fila de más arriba (sus categorías y «Todos»)
#   attr "bloques" y "col_vars": la variable (nombre) de cada encabezado de fila y de cada columna de la tabla ("" en las
#                   etiquetas y los totales), para elegir en un informe las que enseña cada página
# `todos`: con variable de control, dónde va el bloque de todos los casos («no», «izq», «der»).
# `mostrar`: cuáles de las tres filas de la prueba salen («chi», «sig», «v»); cada una se puede quitar por separado.
# `asteriscos`: con qué se comparan las casillas para marcarlas («resto», «total» o «no»; ver cruces_t_casillas).
# `simbolos`: en qué vistas («pct_col», «pct_row») la marca son asteriscos (*, **, ***); en las demás va en cursiva.
# Las numéricas solo salen en los % verticales (media, desviación y prueba) y en las frecuencias (casos con dato).
cruces_tabla <- function(cubo, estadistico = "pct_col", ponderado = cubo$ponderado, cols = NULL, pruebas = NULL,
                         mostrar = NULL, asteriscos = "resto", simbolos = NULL, todos = "no") {
  e <- cruces_estructura(cubo, estadistico, ponderado, cols, pruebas, mostrar, asteriscos, simbolos, todos = todos)
  filas <- lapply(e$filas, function(f) {
    v <- cruces_formatear(f$valores, f$fmt)
    if (!is.null(f$fmt_tot)) v[e$tot_cols] <- cruces_formatear(f$valores[e$tot_cols], f$fmt_tot)
    if (!is.null(f$estrellas) && e$con_ast) v <- paste0(v, strrep("*", abs(f$estrellas)))
    if (!is.null(f$dagas) && e$con_ast) v <- paste0(v, strrep("†", f$dagas))
    c(f$etiqueta, v)
  })
  tab <- as.data.frame(do.call(rbind, filas), stringsAsFactors = FALSE)
  names(tab) <- c("Categoría", e$nombres)
  roles <- vapply(e$filas, function(f) f$rol, "")
  attr(tab, "cabeceras") <- which(roles == "cab")
  attr(tab, "cab_superior") <- e$cab_superior
  attr(tab, "cab_control") <- e$cab_control
  attr(tab, "roles") <- roles
  con_filas <- Filter(function(b) b$tipo != "num" || e$estadistico %in% c("pct_col", "n"), cubo$filas)
  attr(tab, "bloques") <- unname(vapply(con_filas, function(b) b$var, ""))
  attr(tab, "col_vars") <- c("", e$col_vars)
  attr(tab, "cifras") <- TRUE                                  # todo lo que no es la etiqueta: cifras, a la derecha
  # casillas que difieren de la referencia: de -3 a 3 (asteriscos de significación, con el signo de la diferencia)
  marcas <- function(que) do.call(rbind, lapply(e$filas, function(f) c(0L, if (is.null(f[[que]])) rep(0L, length(f$valores)) else as.integer(f[[que]]))))
  sig <- marcas("estrellas")
  if (any(sig != 0)) {
    attr(tab, "sig_celdas") <- sig
    attr(tab, "sig_texto") <- cruces_sig_texto(e$estadistico, e$asteriscos)
    attr(tab, "sig_ast") <- e$con_ast
  }
  # casillas del bloque «Todos» en las que la relación no es igual en todas las categorías de control (1 a 3)
  daga <- marcas("dagas")
  if (any(daga != 0)) {
    attr(tab, "inter_celdas") <- daga
    attr(tab, "inter_texto") <- e$control_inter
    attr(tab, "sig_ast") <- e$con_ast
  }
  # con asteriscos, todas las columnas de categorías llevan la suya para las marcas (los Total no se marcan)
  if (e$con_ast && (any(sig != 0) || any(daga != 0))) attr(tab, "col_ast") <- !seq_along(tab) %in% c(1L, e$tot_cols + 1L)
  tab
}

# La tabla que se guarda de un cruce (`x`, su resultado) para los informes: con todas las variables de columna. En la
# receta, `cols` sigue diciendo cuáles se veían, que son las que un informe enseña de entrada.
cruces_completa <- function(x, spec) {
  cruces_tabla(x$cubo, spec$estadistico %||% c(col = "pct_col", row = "pct_row", total = "pct_tot")[[spec$pct %||% "col"]],
               !isFALSE(spec$ponderado), mostrar = spec$mostrar, asteriscos = spec$asteriscos %||% "resto",
               simbolos = spec$simbolos, todos = spec$todos %||% "no")
}

# La nota que explica una tabla amplia: qué prueba lleva, qué significan las marcas y cómo se leen los % de cada tipo de variable.
cruces_notas <- function(cubo, estadistico = "pct_col", ponderado = cubo$ponderado, mostrar = NULL, asteriscos = "resto",
                         simbolos = NULL, todos = "no") {
  if (is.null(mostrar)) mostrar <- c("chi", "sig", "v")
  inter <- !is.null(cubo$inter) && (todos != "no" || is.null(cubo$control))   # ¿se ve el bloque «Todos»?
  solo <- inter && is.null(cubo$control)                                       # ¿es lo único que se ve?
  if (is.null(simbolos)) simbolos <- cruces_vistas_ast
  total <- identical(asteriscos, "total")
  marcas <- !identical(asteriscos, "no") && !(total && estadistico == "n")
  con_ast <- estadistico %in% simbolos
  colores <- if (con_ast) t_(" Los asteriscos van en naranja si la casilla está por encima y en azul si está por debajo.")
  pond <- isTRUE(ponderado) && cubo$ponderado
  tipos <- vapply(cubo$filas, function(b) b$tipo, "")
  hay_mr <- any(tipos == "mr") || any(vapply(cubo$columnas, function(cc) cc$tipo, "") == "mr")
  trimws(paste0(
    if (!is.null(cubo$control)) paste0(t_("Los porcentajes, las pruebas y las marcas se calculan dentro de cada categoría de «"),
                                       cubo$control$label, t_("». Solo cuentan los casos con dato en esa variable. ")),
    if (!solo && estadistico == "pct_col" && length(mostrar)) paste0(
      t_("Prueba de cada variable de las filas con cada variable de las columnas: χ² de Pearson"),
      if (pond) t_(" (con ponderación, la p sale de la corrección de Rao-Scott)"),
      if (any(tipos == "num")) t_(" y, en las numéricas, ANOVA (F)"), ". ",
      if ("sig" %in% mostrar) paste0(t_("En Sig., * indica p < 0,05; .a: no se puede calcular; c: la frecuencia esperada mínima es menor que 1; "),
                                     t_("d: más del 20% de las casillas tienen una frecuencia esperada menor que 5. ")),
      if ("v" %in% mostrar) t_("V de Cramér (Eta en las numéricas): intensidad de la asociación, de 0 a 1. "),
      if (hay_mr) t_("Los conjuntos de respuesta múltiple no llevan χ². ")),
    if (!solo && marcas && any(tipos != "num") && estadistico == "pct_tot") paste0(
      if (con_ast) t_("*, ** y *** indican") else t_("La cursiva indica"),
      t_(" que en la casilla hay más o menos casos de los esperados si las dos variables no estuvieran asociadas (residuos "),
      t_("ajustados de Haberman; "), if (con_ast) t_("p < 0,05, 0,01 y 0,001") else t_("p < 0,05"), t_(" a dos colas"),
      if (pond) t_("; con ponderación, con el tamaño efectivo de la muestra"), "). "),
    if (!solo && marcas && any(tipos != "num") && estadistico != "pct_tot") paste0(
      if (con_ast) t_("*, ** y *** indican") else t_("La cursiva indica"),
      if (total && estadistico == "pct_row") paste0(t_(" que el % horizontal de la fila en esa columna difiere del % de casos "),
                                                    t_("que hay en la columna, tomado como valor de referencia"))
      else paste0(t_(" que el % vertical de la columna en esa fila difiere del "),
                  if (total) t_("de la columna Total, tomado como valor de referencia") else t_("de las demás columnas juntas")),
      t_(" (prueba t; "), if (con_ast) t_("p < 0,05, 0,01 y 0,001") else t_("p < 0,05"),
      if (pond) t_("; con ponderación, con tamaños efectivos de muestra"), "). "),
    if (!solo && marcas && any(tipos == "num") && estadistico == "pct_col") paste0(
      t_("En las numéricas, la media "), if (con_ast) t_("con asteriscos") else t_("en cursiva"), t_(" difiere de la "),
      if (total) t_("media total, tomada como valor de referencia") else t_("media de los demás casos"),
      t_(" (prueba t). ")),
    if (!solo && marcas && con_ast) paste0(trimws(colores), " "),
    if (inter) cruces_nota_interaccion(cubo, estadistico, pond, mostrar, asteriscos, con_ast, solo),
    if (any(tipos == "num") && !estadistico %in% c("pct_col", "n"))
      t_("Las variables numéricas no salen en esta vista (solo en los % verticales y en las frecuencias). "),
    if (hay_mr && !isTRUE(cubo$por_opcion)) t_("En los conjuntos de respuesta múltiple los % son sobre los casos que responden al conjunto y suman más de 100%. "),
    if (isTRUE(cubo$por_opcion)) paste0(t_("En los conjuntos de respuesta múltiple los % suman más de 100%. En los que calculan cada opción "),
                                        t_("sobre quienes contestan su pregunta, la base cambia de una opción a otra. ")),
    if (is.null(cubo$control)) t_("La columna Total cuenta todos los casos con dato en la variable de las filas.")
    else t_("Cada columna Total cuenta los casos de su bloque con dato en la variable de las filas.")))
}

# Lo que la nota dice de las pruebas de interacción del bloque «Todos».
cruces_nota_interaccion <- function(cubo, estadistico, pond, mostrar, asteriscos, con_ast, solo) {
  control <- cubo$inter$control
  tipos <- vapply(cubo$filas, function(b) b$tipo, "")
  hay_mr <- any(tipos == "mr") || any(vapply(cubo$columnas, function(cc) cc$tipo, "") == "mr")
  pruebas <- estadistico == "pct_col" && any(c("chi", "sig") %in% mostrar)
  marcas <- !identical(asteriscos, "no")
  if (!pruebas && !marcas) return(NULL)
  paste0(
    if (solo) t_("Las pruebas son de interacción: ") else t_("En el bloque «Todos», en cambio, las pruebas son de interacción: "),
    t_("contrastan que la relación entre la variable de las filas y la de las columnas es igual en todas las categorías de «"),
    control, "». ",
    if (pruebas) paste0(t_("El χ² de interacción es el de toda la tabla de cada par de variables (modelo loglineal sin la "),
                        t_("interacción de las tres)"),
                        if (any(tipos == "num")) t_(" y, en las numéricas, la F es la de la interacción en el análisis de varianza"),
                        if (solo && "sig" %in% mostrar) t_("; en Sig., * indica p < 0,05"), ". "),
    if (marcas) paste0(if (con_ast) t_("†, †† y ††† señalan") else t_("La cursiva señala"),
                       t_(" las casillas en las que el exceso o defecto no es igual en todas las categorías (cada casilla en su "),
                       t_("tabla 2 × 2 × "), length(cubo$grupos) %||% "K", t_(": su fila y su columna frente a las demás; "),
                       if (con_ast) t_("p < 0,05, 0,01 y 0,001") else t_("p < 0,05"),
                       t_("; no se marcan las que tienen alguna frecuencia esperada menor que 1). ")),
    if (isTRUE(cubo$inter$medio) && any(tipos != "num")) t_("Antes de estas pruebas se ha sumado 0,5 a las casillas vacías. "),
    if (hay_mr) t_("Los conjuntos de respuesta múltiple solo llevan la prueba de cada casilla. "),
    if (pond) t_("Con ponderación, cada categoría entra con su tamaño efectivo. "))
}

# Variable de control: bloques y pestañas -------------------------------------------------------------------------

cruces_todos <- "__todos__"                      # valor de la pestaña «Todos»

# Las pestañas de un cruce con variable de control (título = valor), en el orden de los bloques de la tabla.
cruces_pestanas <- function(cubo, todos = "no") {
  v <- stats::setNames(cubo$control$niveles, cubo$control$niveles)
  t <- c(Todos = cruces_todos)
  if (identical(todos, "izq")) c(t, v) else if (identical(todos, "der")) c(v, t) else v
}

# El cruce de un solo bloque: el de una categoría de control o el de todos los casos.
cruces_bloque <- function(cubo, pestana) {
  if (identical(pestana, cruces_todos)) {
    cubo$control <- cubo$grupos <- NULL
    return(cubo)
  }
  b <- cubo$grupos[[pestana]]
  if (is.null(b)) stop(t_("Ya no hay casos en esa categoría de la variable de control."))
  b
}

# ¿Hay que verlo por pestañas? Si todos los bloques juntos no caben en la pantalla.
cruces_en_pestanas <- function(cubo, cols = NULL, todos = "no") {
  if (is.null(cubo$control)) return(FALSE)
  cols <- if (is.null(cols)) names(cubo$columnas) else intersect(names(cubo$columnas), cols)
  n <- sum(vapply(cubo$columnas[cols], function(x) length(x$niveles), 1L))
  (length(cubo$grupos) + !identical(todos, "no")) * n > cruces_max_columnas
}

# Las variables de filas y columnas de la tabla. Con una sola a cada lado y la de columnas numérica (y la de filas no),
# se intercambian: las numéricas solo caben en las filas.
cruces_lados <- function(d, filas, columnas) {
  num <- function(v) !startsWith(v, "mr:") && is.numeric(d[[v]])
  if (length(filas) == 1 && length(columnas) == 1 && num(columnas) && !num(filas)) list(filas = columnas, columnas = filas)
  else list(filas = filas, columnas = columnas)
}

# ¿Lleva gráfico por paneles? Con una variable a cada lado (no conjuntos): dos categóricas o una numérica y una categórica.
cruces_con_grafico <- function(d, filas, columnas) {
  length(filas) == 1 && length(columnas) == 1 && !startsWith(filas, "mr:") && !startsWith(columnas, "mr:") &&
    filas != columnas && chart_kind(d, filas, columnas) %in% c("catcat", "numcat")
}

# Un resultado de Explorar (con la forma de los demás: title, subtitle, table, stats, plot) para una tabla amplia.
# `cubo`: el cálculo ya hecho (la pantalla lo guarda para no repetirlo al cambiar de estadístico o de columnas visibles).
# Con `control`: `todos` dice dónde va el bloque de todos los casos; `pestana`, que solo se quiere la tabla de un bloque.
explore_cruces <- function(d, filas, columnas, weight = NULL, estadistico = "pct_col", cols = NULL, ponderado = TRUE,
                           orden = "original", finales = TRUE, ordinales = FALSE, cubo = NULL, mostrar = NULL,
                           asteriscos = "resto", simbolos = NULL, control = NULL, todos = "no", pestana = NULL, medio = FALSE) {
  if (is.null(mostrar)) mostrar <- c("chi", "sig", "v")
  if (is.null(cubo)) cubo <- cruces_calcular(d, filas, columnas, weight, orden, finales, ordinales, control, medio)
  nombre_control <- cubo$control$label
  grupos <- length(cubo$grupos)
  bloque <- NULL
  if (!is.null(pestana) && !is.null(cubo$control)) {
    bloque <- if (identical(pestana, cruces_todos)) "Todos" else paste0(nombre_control, ": ", pestana)
    cubo <- cruces_bloque(cubo, pestana)
  }
  pond <- isTRUE(ponderado) && cubo$ponderado
  tab <- cruces_tabla(cubo, estadistico, pond, cols, mostrar = mostrar, asteriscos = asteriscos, simbolos = simbolos,
                      todos = todos)
  k <- function(n, s, p) paste(n, if (n == 1) s else p)
  stats <- cruces_notas(cubo, estadistico, pond, mostrar, asteriscos, simbolos, todos)
  if (!is.null(bloque)) {
    stats <- paste0(if (bloque == "Todos") t_("Todos los casos con dato en la variable de control. ")
                    else paste0(t_("Solo los casos de «"), bloque, "». "), stats)
  }
  # con variable de control y una sola variable a cada lado, el título las nombra
  titulo <- if (!is.null(nombre_control) && length(cubo$filas) == 1 && length(cubo$columnas) == 1) {
    paste(cubo$filas[[1]]$label, t_("según"), tolower(cubo$columnas[[1]]$label))
  } else {
    paste0(t_("Cruce de "), k(length(cubo$filas), "variable", "variables"), t_(" en filas por "),
           k(length(cubo$columnas), "variable", "variables"), t_(" en columnas"))
  }
  if (!is.null(nombre_control)) {
    titulo <- paste0(titulo, if (is.null(bloque)) paste0(t_(", por "), tolower(nombre_control)) else paste0(" · ", bloque))
  }
  list(title = titulo,
       subtitle = paste0(t_(cruces_estadisticos[[estadistico]]), " · ", fmt_int(round(if (pond) cubo$bases$total_w else cubo$bases$total_sp)),
                         t_(" casos"), if (pond) t_(" · ponderado") else if (cubo$ponderado) t_(" · sin ponderar"),
                         if (!is.null(nombre_control) && is.null(bloque)) paste0(t_(" · control: "), nombre_control, " (", grupos, t_(" categorías)"))),
       table = tab, stats = stats, plot = NULL, kind = "cruces", cubo = cubo, cabeceras = attr(tab, "cabeceras"))
}

# «Tres variables»: la tabla amplia (la variable de control abarca a las columnas) y, con una variable a cada lado, el
# gráfico por paneles. Las recetas anteriores a la tabla amplia solo llevan v1, v2, v3 y el tipo de porcentaje.
explore_tres <- function(d, spec, cubo = NULL) {
  filas <- spec$filas %||% spec$v1; columnas <- spec$columnas %||% spec$v2
  lados <- cruces_lados(d, filas, columnas)
  orden <- spec$orden %||% "original"; finales <- !isFALSE(spec$finales); ordinales <- isTRUE(spec$ordinales)
  pct <- spec$pct %||% "col"
  estadistico <- spec$estadistico %||% c(col = "pct_col", row = "pct_row", total = "pct_tot")[[pct]]
  ponderado <- !isFALSE(spec$ponderado)
  r <- explore_cruces(d, lados$filas, lados$columnas, weight = spec$weight, estadistico = estadistico, cols = spec$cols,
                      ponderado = ponderado, orden = orden, finales = finales, ordinales = ordinales, cubo = cubo,
                      mostrar = spec$mostrar, asteriscos = spec$asteriscos %||% "resto", simbolos = spec$simbolos,
                      control = spec$v3, todos = spec$todos %||% "no", pestana = spec$pestana, medio = isTRUE(spec$medio))
  if (is.null(spec$pestana) && cruces_con_grafico(d, filas, columnas)) {
    dg <- reordenar_categorias(d, c(filas, columnas, spec$v3), spec$weight, orden, finales, ordinales)
    g <- tryCatch(explore_three(dg, filas, columnas, spec$v3, weight = if (ponderado) spec$weight,
                                pct = switch(estadistico, pct_row = "row", pct_tot = "total", "col"), chart = spec$chart,
                                ic = isTRUE(spec$ic)),
                  error = function(e) NULL)
    if (!is.null(g)) {
      r$plot <- g$plot; r$pd <- g$pd; r$chart <- g$chart; r$grafico <- g$kind; r$sin_leyenda <- g$sin_leyenda
      r$ic <- g$ic; r$subtitle <- paste0(r$subtitle, ic_subtitulo(g$ic))
      r$stats <- paste(g$stats, r$stats)                      # delante, el resumen de las pruebas de cada grupo
    }
  }
  r
}

# Columnas de categorías (sin contar el Total) que caben en la pantalla; más de estas hay que verlas por partes.
cruces_max_columnas <- 8L

# Categorías que puede tener la variable de control
cruces_max_control <- 12L

# Qué variables de columna se ven al empezar: la primera y, si caben, la segunda.
cruces_cols_defecto <- function(niveles) {
  # `niveles`: número de categorías de cada variable de columna (con nombre), en su orden
  if (!length(niveles)) return(character())
  sel <- names(niveles)[1]
  if (length(niveles) > 1 && niveles[[1]] + niveles[[2]] <= cruces_max_columnas) sel <- names(niveles)[1:2]
  sel
}

# ¿Caben estas variables de columna a la vez? Una sola siempre cabe, por grande que sea.
cruces_caben <- function(niveles) length(niveles) <= 1 || sum(niveles) <= cruces_max_columnas

# Nombres de columna que se entienden solos: «Variable: categoría» y, con variable de control, su categoría delante.
cruces_nombres_planos <- function(tab) {
  nom <- names(tab)
  sup <- attr(tab, "cab_superior"); ctl <- attr(tab, "cab_control")
  for (k in which(nzchar(sup$texto))) nom[sup$desde[k]:sup$hasta[k]] <- paste0(sup$texto[k], ": ", nom[sup$desde[k]:sup$hasta[k]])
  for (k in seq_len(NROW(ctl))) { j <- ctl$desde[k]:ctl$hasta[k]; nom[j] <- paste0(ctl$texto[k], " · ", nom[j]) }
  nom
}

# Tabla plana para el CSV: una fila de cabecera (ver cruces_nombres_planos), la variable de fila repetida en cada fila y
# sin las filas de encabezado de bloque. Lleva todas las variables de columna.
cruces_plana <- function(cubo, estadistico = "pct_col", ponderado = cubo$ponderado, mostrar = NULL, asteriscos = "resto",
                         simbolos = NULL, todos = "no") {
  tab <- cruces_tabla(cubo, estadistico, ponderado, mostrar = mostrar, asteriscos = asteriscos, simbolos = simbolos,
                      todos = todos)
  roles <- attr(tab, "roles")
  bloque <- character(length(roles)); actual <- t_("Todos los casos")
  for (i in seq_along(roles)) { if (roles[i] == "cab") actual <- tab[[1]][i]; bloque[i] <- actual }
  nom <- cruces_nombres_planos(tab)
  plana <- cbind(Variable = bloque, tab)[roles != "cab", , drop = FALSE]
  names(plana) <- c("Variable", nom)
  rownames(plana) <- NULL
  plana
}

# El cálculo de un cruce a partir de la receta del resultado (con la opción «Nombres de las variables» de la receta).
cruces_cubo_de_spec <- function(d, spec) {
  if (!is.null(spec$nombres)) {
    old <- options(caring.nombres = spec$nombres)
    on.exit(options(old), add = TRUE)
  }
  tres <- identical(spec$mode, "three")
  l <- if (tres) cruces_lados(d, spec$filas %||% spec$v1, spec$columnas %||% spec$v2)
       else list(filas = spec$filas, columnas = spec$columnas)
  cruces_calcular(d, l$filas, l$columnas, weight = spec$weight, orden = spec$orden %||% "original",
                  finales = !isFALSE(spec$finales), ordinales = isTRUE(spec$ordinales), control = if (tres) spec$v3,
                  medio = isTRUE(spec$medio))
}

# Cuántas columnas de categorías (u opciones, si es un conjunto múltiple) tiene una variable de columna.
cruces_n_categorias <- function(d, v) {
  if (startsWith(v, "mr:")) return(tryCatch(ncol(mr_incidences(d, mr_find(d, v))), error = function(e) 0L))
  if (v %in% names(d) && is.factor(d[[v]])) nlevels(d[[v]]) else 0L
}

# Excel de una tabla amplia (el modelo de docs/ejemplo.xlsx) ---------------------------------------------------
#
# Una pestaña por vista. Cada una lleva la cabecera de dos filas (la variable de columna combinada sobre sus
# categorías; Total combinado hacia abajo), los paneles inmovilizados (cabecera y filas de casos; etiquetas y Total), un bloque por
# variable de fila separado por una línea en blanco (en las frecuencias, sus casos van en la línea del nombre), números de verdad con su formato (los % en puntos, como el
# modelo: 49,3 y no 49,3%) y las filas de la prueba que se hayan elegido (`mostrar`). Lleva TODAS las variables
# de columna, no solo las que se ven en pantalla. Con variable de control, una tercera fila de cabecera arriba con sus
# categorías (y «Todos», según `todos`), cada una sobre su bloque de columnas.

cruces_titulos <- c(pct_col = "% VERTICAL", pct_row = "% HORIZONTAL", pct_tot = "% TOTAL", n = "FRECUENCIAS")

# Las pestañas de un libro: lista de list(nombre, estadistico, ponderado). Con variable de peso, cada vista va
# ponderada y sin ponderar («s.p.»); sin ella, solo una vez.
cruces_hojas <- function(cubo) {
  vistas <- t_n(c("%Vertical" = "pct_col", "%Horizontal" = "pct_row", "%Total" = "pct_tot", "Frecuencias" = "n"))
  unlist(lapply(seq_along(vistas), function(k) {
    h <- list(list(nombre = names(vistas)[k], estadistico = vistas[[k]], ponderado = cubo$ponderado))
    if (cubo$ponderado) h[[2]] <- list(nombre = paste(names(vistas)[k], "s.p."), estadistico = vistas[[k]], ponderado = FALSE)
    h
  }), recursive = FALSE)
}

# Nombre de pestaña que Excel admite: 31 caracteres como mucho, sin []*?/\\: y sin repetir (tampoco con otras mayúsculas).
cruces_nombre_hoja <- function(x, usados = character()) {
  x <- trimws(gsub("^'+|'+$", "", gsub("[][*?/\\\\:]", " ", x)))
  corta <- function(s, n) if (nchar(s) > n) paste0(trimws(substr(s, 1, n - 1)), "…") else s
  res <- corta(x, 31); k <- 1L
  while (tolower(res) %in% tolower(usados)) { k <- k + 1L; res <- paste(corta(x, 30 - nchar(k)), k) }
  res
}

cruces_hoja_xlsx <- function(wb, nombre, e, tc, notas = character(), con_peso = FALSE) {
  openxlsx::addWorksheet(wb, nombre)
  nc <- length(e$nombres) + 1L                                 # columnas de la tabla: etiqueta, Total y categorías
  roles <- vapply(e$filas, function(f) f$rol, "")
  ctl <- e$cab_control                          # con variable de control, una fila más de cabecera: sus categorías
  alto <- if (is.null(ctl)) 2L else 3L          # filas de la cabecera
  pos <- alto + seq_along(roles) + cumsum(roles == "cab")       # fila de la hoja de cada fila de la tabla (línea en blanco antes de cada bloque)
  ultima <- max(pos)
  sup <- e$cab_superior
  hay_prueba <- any(roles %in% c("chi", "sig", "v"))
  # con asteriscos, cada categoría ocupa dos columnas: el número y, al lado, sus asteriscos; así los
  # números quedan alineados a la derecha. xcol: columna de la hoja de cada columna de la tabla.
  con_ast <- e$con_ast && any(vapply(e$filas, function(f) any(f$estrellas != 0) || any(f$dagas != 0), TRUE))
  totales <- e$tot_cols + 1L                                    # columnas de la tabla que son un Total: sin asteriscos
  ancho <- 1L + (con_ast & !seq_len(nc) %in% c(1L, totales))    # columnas de la hoja que ocupa cada una
  xcol <- cumsum(c(1L, ancho[-nc]))
  ncx <- sum(ancho)
  hasta_x <- function(j) xcol[j] + ancho[j] - 1L                # última columna de la hoja de la columna j de la tabla
  titulo <- paste0(t_(cruces_titulos[[e$estadistico]]), if (hay_prueba) t_(" con estadísticos"),
                   if (con_peso) if (e$ponderado) t_(" · ponderado") else t_(" · sin ponderar"))

  # cabecera: la variable de columna sobre sus categorías y, con variable de control, sus categorías por encima
  openxlsx::writeData(wb, nombre, titulo, startRow = 1, startCol = 1)
  openxlsx::mergeCells(wb, nombre, cols = 1, rows = seq_len(alto))
  for (k in seq_len(NROW(ctl))) {
    a <- xcol[ctl$desde[k]]; b <- hasta_x(ctl$hasta[k])
    openxlsx::writeData(wb, nombre, ctl$texto[k], startRow = 1, startCol = a)
    if (b > a) openxlsx::mergeCells(wb, nombre, cols = a:b, rows = 1)
  }
  fv <- alto - 1L                                               # la fila de las variables de columna
  for (k in seq_len(nrow(sup))) {
    a <- xcol[sup$desde[k]]; b <- hasta_x(sup$hasta[k])
    total <- !nzchar(sup$texto[k])
    openxlsx::writeData(wb, nombre, if (total) "Total" else sup$texto[k], startRow = fv, startCol = a)
    if (total) openxlsx::mergeCells(wb, nombre, cols = a, rows = fv:alto)
    else if (b > a) openxlsx::mergeCells(wb, nombre, cols = a:b, rows = fv)
  }
  for (j in setdiff(seq_len(nc)[-1], totales)) {
    openxlsx::writeData(wb, nombre, e$nombres[j - 1L], startRow = alto, startCol = xcol[j])
    if (ancho[j] == 2L) openxlsx::mergeCells(wb, nombre, cols = xcol[j] + 0:1, rows = alto)
  }
  openxlsx::addStyle(wb, nombre, openxlsx::createStyle(textDecoration = "bold", fgFill = tc$head, fontColour = tc$head_text,
                       halign = "center", valign = "center", wrapText = TRUE, border = "bottom"),
                     rows = seq_len(alto), cols = 1:ncx, gridExpand = TRUE)
  openxlsx::addStyle(wb, nombre, openxlsx::createStyle(halign = "left"), rows = seq_len(alto), cols = 1, gridExpand = TRUE, stack = TRUE)

  # cuerpo: etiquetas y valores (los % en puntos; el Total, con su formato si es distinto)
  for (i in seq_along(e$filas)) {
    f <- e$filas[[i]]
    openxlsx::writeData(wb, nombre, f$etiqueta, startRow = pos[i], startCol = 1)
    v <- f$valores
    if (f$fmt != "txt") {
      v <- as.numeric(v); v[!is.finite(v)] <- NA_real_
      if (f$fmt == "pct") { esc <- rep(100, length(v)); if (identical(f$fmt_tot, "int")) esc[e$tot_cols] <- 1; v <- v * esc }
    }
    if (f$rol == "cab" && f$fmt == "txt") next                 # la línea del nombre, si no lleva los casos
    for (j in seq_along(v)) {                                   # los valores, en su columna (con asteriscos, saltando la de las estrellas)
      if (!con_ast) break
      openxlsx::writeData(wb, nombre, v[j], startRow = pos[i], startCol = xcol[j + 1L], colNames = FALSE)
    }
    if (!con_ast) openxlsx::writeData(wb, nombre, rbind(v), startRow = pos[i], startCol = 2, colNames = FALSE)
  }
  vcols <- xcol[-1]                                             # columnas de la hoja con valores
  formatos <- c(int = "#,##0", pct = "#,##0.0", dec = "#,##0.00", stat = "#,##0.00", stat3 = "0.000")
  for (fm in names(formatos)) {
    filas_fm <- pos[vapply(e$filas, function(f) f$fmt == fm, TRUE)]
    if (length(filas_fm)) openxlsx::addStyle(wb, nombre, openxlsx::createStyle(numFmt = formatos[[fm]]),
                                             rows = filas_fm, cols = vcols, gridExpand = TRUE)
  }
  ft <- pos[vapply(e$filas, function(f) !is.null(f$fmt_tot) && f$rol != "cab", TRUE)]
  if (length(ft)) openxlsx::addStyle(wb, nombre, openxlsx::createStyle(numFmt = formatos[["int"]]), rows = ft,
                                     cols = xcol[totales], gridExpand = TRUE, stack = TRUE)
  # estrellas: una columna al lado de cada categoría, con el texto alineado a la izquierda
  if (con_ast) {
    for (j in which(ancho == 2L)) {
      signo <- vapply(e$filas, function(f) if (is.null(f$estrellas)) 0 else f$estrellas[j - 1L], 0)
      daga <- vapply(e$filas, function(f) if (is.null(f$dagas)) 0 else f$dagas[j - 1L], 0)
      est <- ifelse(daga > 0, strrep("†", daga), ifelse(signo == 0, NA_character_, strrep("*", abs(signo))))
      if (any(!is.na(est))) {
        col <- rep(NA_character_, ultima - alto); col[pos - alto] <- est
        openxlsx::writeData(wb, nombre, col, startRow = alto + 1L, startCol = xcol[j] + 1L, colNames = FALSE)
      }
    }
    openxlsx::addStyle(wb, nombre, openxlsx::createStyle(halign = "left", textDecoration = "bold"),
                       rows = (alto + 1L):ultima, cols = xcol[ancho == 2L] + 1L, gridExpand = TRUE, stack = TRUE)
  }
  # color de los asteriscos o, en las vistas sin ellos, cursiva en el número
  for (i in seq_along(e$filas)) {
    js <- which(e$filas[[i]]$dagas > 0)
    if (length(js)) {
      estilo <- if (con_ast) openxlsx::createStyle(fontColour = cruces_color_inter) else openxlsx::createStyle(textDecoration = "italic")
      openxlsx::addStyle(wb, nombre, estilo, rows = pos[i], cols = xcol[js + 1L] + if (con_ast) 1L else 0L, stack = TRUE)
    }
    est <- e$filas[[i]]$estrellas
    if (is.null(est)) next
    for (s in c(1, -1)) {
      js <- which(sign(est) == s)
      if (!length(js)) next
      estilo <- if (con_ast) openxlsx::createStyle(fontColour = cruces_colores[[if (s > 0) "arriba" else "abajo"]])
                else openxlsx::createStyle(textDecoration = "italic")
      openxlsx::addStyle(wb, nombre, estilo, rows = pos[i], cols = xcol[js + 1L] + if (con_ast) 1L else 0L, stack = TRUE)
    }
  }
  txt <- pos[vapply(e$filas, function(f) f$fmt == "txt" && f$rol != "cab", TRUE)]
  if (length(txt)) openxlsx::addStyle(wb, nombre, openxlsx::createStyle(halign = "right"), rows = txt, cols = vcols, gridExpand = TRUE)
  cab <- pos[roles == "cab"]
  if (length(cab)) openxlsx::addStyle(wb, nombre, openxlsx::createStyle(textDecoration = "bold", fgFill = tc$low, border = "top"),
                                      rows = cab, cols = 1:ncx, gridExpand = TRUE, stack = TRUE)
  tot <- pos[roles == "total"]
  if (length(tot)) openxlsx::addStyle(wb, nombre, openxlsx::createStyle(textDecoration = "bold", border = "top"),
                                      rows = tot, cols = 1:ncx, gridExpand = TRUE, stack = TRUE)
  # una raya a la izquierda de cada variable de columna
  if (nrow(sup) > 1) openxlsx::addStyle(wb, nombre, openxlsx::createStyle(border = "left", borderStyle = "thin"),
                                        rows = 1:ultima, cols = xcol[sup$desde], gridExpand = TRUE, stack = TRUE)
  # y una más gruesa donde empieza cada categoría de control
  if (!is.null(ctl)) openxlsx::addStyle(wb, nombre, openxlsx::createStyle(border = "left", borderStyle = "medium"),
                                        rows = 1:ultima, cols = xcol[ctl$desde], gridExpand = TRUE, stack = TRUE)
  openxlsx::setColWidths(wb, nombre, 1, min(60, max(24, max(nchar(vapply(e$filas, function(f) f$etiqueta, ""))) + 2)))
  if (con_ast) {
    openxlsx::setColWidths(wb, nombre, xcol[totales], 13)
    openxlsx::setColWidths(wb, nombre, xcol[ancho == 2L], 10)
    openxlsx::setColWidths(wb, nombre, xcol[ancho == 2L] + 1L, 4)
  } else openxlsx::setColWidths(wb, nombre, 2:ncx, 13)
  # Excel no ajusta solo el alto de las celdas combinadas: si el nombre de una categoría de control no cabe, más alto
  if (!is.null(ctl)) {
    anchos <- ifelse(seq_len(ncx) %in% xcol[totales], 13, if (con_ast) 10 else 13)
    if (con_ast) anchos[xcol[ancho == 2L] + 1L] <- 4
    cabe <- vapply(seq_len(nrow(ctl)), function(k) sum(anchos[xcol[ctl$desde[k]]:hasta_x(ctl$hasta[k])]), 0)
    lineas <- max(ceiling(nchar(ctl$texto) / cabe))
    if (lineas > 1) openxlsx::setRowHeights(wb, nombre, rows = 1, heights = 15 * lineas)
  }
  # fijas, además de la cabecera, las filas de casos de arriba (una, o dos si está la de sin ponderar), para comparar con
  # ellas al bajar; y las etiquetas y el Total, al desplazarse a la derecha (con variable de control, el primer Total
  # solo se fija si es el de todos los casos: el de un grupo no vale para los demás)
  openxlsx::freezePane(wb, nombre, firstActiveRow = alto + 1L + sum(cumprod(roles == "base")),
                       firstActiveCol = if (isFALSE(e$fija_total)) 2 else 3)
  # notas al pie
  notas <- notas[nzchar(notas)]
  if (length(notas)) openxlsx::writeData(wb, nombre, notas, startRow = ultima + 2, startCol = 1)
  invisible(nombre)
}

export_cruces_xlsx <- function(cubo, file, mostrar = NULL, pal = NULL, hojas = NULL, asteriscos = "resto", simbolos = NULL,
                               todos = "no") {
  tc <- table_colors(pal)
  wb <- openxlsx::createWorkbook()
  # con variable de control, cada variable de columna va en sus propias pestañas: en una sola hoja se repetirían todas en
  # cada bloque. Primero las de una vista (% verticales...) y luego las de la siguiente
  partes <- if (!is.null(cubo$control) && length(cubo$columnas) > 1) as.list(names(cubo$columnas)) else list(NULL)
  usados <- character()
  for (h in hojas %||% cruces_hojas(cubo)) for (v in partes) {
    e <- cruces_estructura(cubo, h$estadistico, h$ponderado, cols = v, mostrar = mostrar, asteriscos = asteriscos,
                           simbolos = simbolos, compacta = TRUE, todos = todos)
    notas <- c(paste0(t_(cruces_estadisticos[[h$estadistico]]), " · ", fmt_int(round(if (e$ponderado) cubo$bases$total_w else cubo$bases$total_sp)),
                      t_(" casos"), if (e$ponderado) t_(" · ponderado") else if (cubo$ponderado) t_(" · sin ponderar")),
               if (h$estadistico == "n") t_("En la línea del nombre de cada variable de las filas van sus casos con dato."),
               cruces_notas(cubo, h$estadistico, e$ponderado, mostrar, asteriscos, simbolos, todos))
    nombre <- cruces_nombre_hoja(paste(c(h$nombre, if (!is.null(v)) cubo$columnas[[v]]$label), collapse = " · "), usados)
    usados <- c(usados, nombre)
    cruces_hoja_xlsx(wb, nombre, e, tc, notas, con_peso = cubo$ponderado)
  }
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
}
