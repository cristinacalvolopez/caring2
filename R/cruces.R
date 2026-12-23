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
#       suman más de 100 %. No tiene χ² (las opciones no son excluyentes).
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
    m <- as.matrix(mr_incidences(d, s))
    valida <- stats::complete.cases(m)
    m[is.na(m)] <- 0
    if (orden %in% c("desc", "asc") && ncol(m) > 1) {
      m <- m[, orden_pos(colSums(m[valida, , drop = FALSE] * w[valida]), orden, colnames(m), finales), drop = FALSE]
    }
    return(list(var = v, tipo = "mr", label = mr_label(s), niveles = colnames(m), Z = m, valida = valida))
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
  stop("«", var_label(d, v), "» es de texto: no se puede usar en una tabla. Cambia su tipo en el paso Datos.")
}

# Resumen de la prueba χ² de un cruce de dos categóricas (chisq_w), con la V de Cramér y las marcas de aviso:
#   a = no se puede calcular
#   c = la frecuencia esperada mínima es menor que 1
#   d = más del 20 % de las casillas tienen una frecuencia esperada menor que 5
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

# Calcula todos los cruces. `filas`: categóricas, conjuntos múltiples («mr:») o numéricas; `columnas`: categóricas o
# conjuntos múltiples. Devuelve las bases de cada columna y, por cada variable de fila, su Total y un cruce con cada
# variable de columna (frecuencias ponderadas _w y sin ponderar _sp; n2: suma de cuadrados de los pesos, para el
# tamaño efectivo; bases de columna, de fila y total; y las pruebas).
cruces_calcular <- function(d, filas, columnas, weight = NULL, orden = "original", finales = TRUE, ordinales = FALSE) {
  filas <- unique(filas[!is.na(filas) & nzchar(filas)])
  columnas <- unique(columnas[!is.na(columnas) & nzchar(columnas)])
  if (!length(filas) || !length(columnas)) stop("Elige al menos una variable en filas y una en columnas.")
  pond <- !is.null(weight) && nzchar(weight)
  w <- weights_of(d, weight)
  vs <- unique(c(filas, columnas))
  V <- stats::setNames(lapply(vs, cruces_variable, d = d, w = w, orden = orden, finales = finales, ordinales = ordinales), vs)
  for (cv in columnas) if (V[[cv]]$tipo == "num") {
    stop("«", V[[cv]]$label, "» es numérica: en columnas solo caben variables categóricas o de respuesta múltiple. ",
         "Agrúpala en categorías en el paso Datos.")
  }
  n_caso <- nrow(d)

  cols <- lapply(stats::setNames(columnas, columnas), function(cv) {
    C <- V[[cv]]
    list(var = cv, label = C$label, tipo = C$tipo, niveles = C$niveles, n_w = colSums(C$Z * w), n_sp = colSums(C$Z))
  })

  # cruce de una variable de fila no numérica con una de columna
  cruzar <- function(R, C) {
    v <- R$valida & C$valida
    Zr <- R$Z[v, , drop = FALSE]; Zc <- C$Z[v, , drop = FALSE]; ww <- w[v]
    prod <- function(p) { m <- crossprod(Zr * p, Zc); dimnames(m) <- list(R$niveles, C$niveles); m }
    suma <- function(Z, p) colSums(Z * p)
    mismas <- identical(R$var, C$var)
    p_w <- if (R$tipo == "cat" && C$tipo == "cat") cruces_prueba(R$f[v], C$f[v], if (pond) ww, mismas)
    list(var = C$var, mismas = mismas,
         n_w = prod(ww), n_sp = prod(1), n2 = prod(ww^2),
         base_col_w = suma(Zc, ww), base_col_sp = suma(Zc, 1), base_col_w2 = suma(Zc, ww^2),
         base_row_w = suma(Zr, ww), base_row_sp = suma(Zr, 1), base_row_w2 = suma(Zr, ww^2),
         base_tot_w = sum(ww), base_tot_sp = sum(v), base_tot_w2 = sum(ww^2),
         prueba_w = p_w,
         prueba_sp = if (pond && !is.null(p_w)) cruces_prueba(R$f[v], C$f[v], NULL, mismas) else p_w)
  }
  # cruce de una numérica (en filas) con una de columna: resumen en cada columna y ANOVA entre las categorías
  cruzar_num <- function(R, C) {
    v <- R$valida & C$valida
    # cada columna y su «resto» (los casos con dato en las dos variables que no están en ella), para la prueba t
    resumen <- function(m) c(cruces_resumen_num(R$x[m], w[m]), n2 = sum(w[m]^2))
    res <- lapply(seq_along(C$niveles), function(j) resumen(v & C$Z[, j] == 1))
    resto <- lapply(seq_along(C$niveles), function(j) resumen(v & C$Z[, j] == 0))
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
      b$cruces <- lapply(stats::setNames(columnas, columnas), function(cv) cruzar(R, V[[cv]]))
    }
    b
  })
  list(filas = bloques, columnas = cols, bases = list(total_w = sum(w), total_sp = n_caso),
       ponderado = pond, weight = if (pond) weight, n_filas = length(filas), n_columnas = length(columnas))
}

# Pruebas t por casilla (para marcar con asteriscos los % horizontales) ----------------------------------------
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
# Devuelve las matrices de t, de p (a dos colas) y de asteriscos: 1 (p < 0,05), 2 (p < 0,01) o 3 (p < 0,001).
cruces_t_casillas <- function(cr, tot_i, base_r, pond = FALSE, metodo = "resto") {
  sfx <- if (pond) "_w" else "_sp"
  n <- cr[[paste0("n", sfx)]]
  bj <- cr[[paste0("base_col", sfx)]]
  bj2 <- if (pond) cr$base_col_w2 else bj                      # sin ponderar, Σw² = Σw = n
  N <- cr[[paste0("base_tot", sfx)]]; N2 <- if (pond) cr$base_tot_w2 else N
  ri <- cr[[paste0("base_row", sfx)]]
  neff_j <- bj^2 / bj2
  pj <- sweep(n, 2, bj, "/")
  if (identical(metodo, "total")) {
    pref <- matrix(tot_i / base_r, nrow(n), ncol(n))
    se <- sqrt(pref * (1 - pref) / matrix(neff_j, nrow(n), ncol(n), byrow = TRUE))
    t <- (pj - pref) / se
    df <- matrix(neff_j - 1, nrow(n), ncol(n), byrow = TRUE)
  } else {
    brest <- N - bj
    neff_r <- brest^2 / (N2 - bj2)
    prest <- sweep(ri - n, 2, brest, "/")
    ppool <- matrix(ri / N, nrow(n), ncol(n))
    se <- sqrt(ppool * (1 - ppool) * (matrix(1 / neff_j, nrow(n), ncol(n), byrow = TRUE) + matrix(1 / neff_r, nrow(n), ncol(n), byrow = TRUE)))
    t <- (pj - prest) / se
    df <- matrix(neff_j + neff_r - 2, nrow(n), ncol(n), byrow = TRUE)
  }
  t[!is.finite(t) | !is.finite(df) | df < 1] <- NA_real_
  p <- 2 * stats::pt(-abs(t), df)
  est <- (p < 0.05) + (p < 0.01) + (p < 0.001)
  est[is.na(est)] <- 0
  if (isTRUE(cr$mismas)) est[] <- 0                             # una variable consigo misma: no se compara
  dimnames(t) <- dimnames(p) <- dimnames(est) <- dimnames(n)
  list(t = t, p = p, estrellas = est)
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

# Cómo se comparan las columnas al marcar con asteriscos los % horizontales
cruces_asteriscos <- c("Con el resto de las columnas" = "resto", "Con el total" = "total", "No marcar" = "no")

# Qué se puede ver de un cruce (estadístico de las casillas)
cruces_estadisticos <- c(pct_col = "% verticales (por columna)", pct_row = "% horizontales (por fila)",
                         pct_tot = "% sobre el total", n = "Frecuencias")

# Texto de la significación: «0,006*», con la marca de aviso detrás («0,000*,d»). Sin cálculo, «.a».
cruces_sig_txt <- function(p, marca = "") {
  if (is.na(p)) return(paste0(".", marca))
  paste0(fmt_num(p, 3), if (p < 0.05) "*", if (nzchar(marca)) paste0(",", marca))
}

# La estructura de una tabla amplia, con los valores SIN formatear (para la pantalla y para el Excel): cada fila lleva su
# etiqueta, sus valores (números, o texto en las de significación), su formato y su papel. Variables de columna elegidas
# en `cols` (por defecto todas). Ver cruces_tabla para el significado de los argumentos.
#   formatos: int (frecuencia), pct (fracción, se ve como %), dec (2 decimales), stat (como dec, vacío si no hay), stat3
#   (3 decimales, vacío si no hay) y txt (texto tal cual)
cruces_estructura <- function(cubo, estadistico = "pct_col", ponderado = cubo$ponderado, cols = NULL, pruebas = NULL,
                              mostrar = NULL, asteriscos = "resto") {
  estadistico <- match.arg(estadistico, names(cruces_estadisticos))
  pond <- isTRUE(ponderado) && cubo$ponderado
  cols <- if (is.null(cols)) names(cubo$columnas) else intersect(names(cubo$columnas), cols)
  if (!length(cols)) stop("Elige al menos una variable de columna para mostrar.")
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
  nueva <- function(etiqueta, valores, rol, fmt, estrellas = NULL, fmt_tot = NULL) {
    filas[[length(filas) + 1]] <<- list(etiqueta = etiqueta, valores = valores, rol = rol, fmt = fmt, estrellas = estrellas,
                                        fmt_tot = fmt_tot)
  }
  # % horizontales: la columna Total lleva las frecuencias (el 100 % de cada fila no dice nada) y las filas de bases
  # (la primera fila) llevan los % horizontales: cómo se reparten los casos entre las columnas
  horiz <- estadistico == "pct_row"

  # filas de bases: una por tipo (ponderada y/o sin ponderar), con el valor del Total y el de cada columna
  base_filas <- function(etq, v_tot, v_cols_fun) {
    for (p in if (pond) c(TRUE, FALSE) else FALSE) {
      vt <- v_tot(p); vc <- unlist(lapply(cols, function(cv) v_cols_fun(cv, p)), use.names = FALSE)
      etiq <- paste0(etq, if (pond && !p) " (sin ponderar)")
      if (horiz) nueva(etiq, c(vt, vc / vt), "base", "pct", fmt_tot = "int") else nueva(etiq, c(vt, vc), "base", "int")
    }
  }
  # las filas de la prueba (valor en la primera columna de cada variable de columna; vacío si no hay prueba)
  fila_prueba <- function(etiqueta, rol, pr, f, fmt) {
    txt <- fmt == "txt"
    v <- if (txt) rep("", nc) else rep(NA_real_, nc)
    v[ini - 1L] <- vapply(pr, function(z) if (is.null(z)) (if (txt) "" else NA_real_) else f(z), if (txt) "" else 0)
    nueva(etiqueta, v, rol, fmt)
  }
  statistic <- function(z) as.numeric(z$statistic)
  sig <- function(z) cruces_sig_txt(z$p, z$marca)
  efecto <- function(z) as.numeric(z$v)

  base_filas(if (horiz) "Todos los casos" else "Casos", function(p) if (p) cubo$bases$total_w else cubo$bases$total_sp,
             function(cv, p) cubo$columnas[[cv]][[paste0("n", sfx(p))]])

  for (b in cubo$filas) {
    if (b$tipo == "num" && !estadistico %in% c("pct_col", "n")) next      # una media no es un porcentaje
    nueva(b$label, rep("", nc), "cab", "txt")
    crs <- b$cruces[cols]
    # base propia de la variable de fila, solo si no son todos los casos (pregunta con filtro)
    if (abs(b$base_w - cubo$bases$total_w) > 1e-8 || abs(b$base_sp - cubo$bases$total_sp) > 1e-8) {
      base_filas("Base de esta variable", function(p) b[[paste0("base", sfx(p))]],
                 function(cv, p) b$cruces[[cv]][[paste0("base_col", sfx(p))]])
    }
    pr <- lapply(crs, function(cr) g(cr, "prueba"))
    hay_prueba <- pruebas && !all(vapply(pr, is.null, TRUE))

    if (b$tipo == "num") {
      tot <- b$total
      if (estadistico == "n") {
        nueva("Casos con dato", c(g(tot, "n"), de_cols(crs, "n")), "total", "int")
        next
      }
      nueva("Media", c(g(tot, "media"), de_cols(crs, "media")), "media", "dec",
            estrellas = if (!identical(asteriscos, "no")) {
              c(0, unlist(lapply(crs, function(cr) cruces_t_medias(cr, tot, pond, asteriscos)$estrellas), use.names = FALSE))
            })
      nueva("Desv. típica", c(g(tot, "sd"), de_cols(crs, "sd")), "desv", "dec")
      if (hay_prueba) {
        if ("chi" %in% mostrar) fila_prueba("F (ANOVA)", "chi", pr, statistic, "stat")
        if ("sig" %in% mostrar) fila_prueba("Sig.", "sig", pr, sig, "txt")
        if ("v" %in% mostrar) fila_prueba("Eta", "v", pr, efecto, "stat3")
      }
      next
    }

    tot <- g(b, "total"); btot <- g(b, "base")
    pm <- lapply(crs, function(cr) {
      m <- g(cr, "n")
      switch(estadistico, n = m, pct_col = sweep(m, 2, g(cr, "base_col"), "/"),
             pct_row = sweep(m, 1, g(cr, "base_row"), "/"), m / g(cr, "base_tot"))
    })
    ptot <- switch(estadistico, n = tot, pct_col = tot / btot, pct_row = tot / tot, tot / btot)
    # casillas cuyo % vertical difiere del de la referencia (el resto o el total): asteriscos en los % horizontales,
    # cursiva en las demás vistas
    ast <- if (!identical(asteriscos, "no")) {
      lapply(crs, function(cr) cruces_t_casillas(cr, tot, btot, pond, asteriscos)$estrellas)
    }
    for (i in seq_along(b$niveles)) {
      nueva(b$niveles[i], c(if (horiz) tot[i] else ptot[i], unlist(lapply(pm, function(m) m[i, ]), use.names = FALSE)), "dato", fmt_cel,
            estrellas = if (!is.null(ast)) c(0, unlist(lapply(ast, function(m) m[i, ]), use.names = FALSE)),
            fmt_tot = if (horiz) "int")
    }
    # fila de total: los casos de cada columna (o su distribución). Con múltiples, solo en frecuencias
    if (estadistico != "pct_col" && (b$tipo == "cat" || estadistico == "n")) {
      bc <- unlist(lapply(crs, function(cr) g(cr, "base_col") / if (estadistico == "n") 1 else g(cr, "base_tot")), use.names = FALSE)
      nueva(if (b$tipo == "cat") "Total" else "Casos (n)", c(if (estadistico %in% c("n", "pct_row")) btot else 1, bc), "total", fmt_cel,
            fmt_tot = if (horiz) "int")
    }
    if (hay_prueba && b$tipo == "cat") {
      if ("chi" %in% mostrar) fila_prueba("Chi-cuadrado", "chi", pr, statistic, "stat")
      if ("sig" %in% mostrar) fila_prueba("Sig.", "sig", pr, sig, "txt")
      if ("v" %in% mostrar) fila_prueba("V de Cramér", "v", pr, efecto, "stat3")
    }
  }
  list(filas = filas, nombres = nombres, cab_superior = cab_sup, estadistico = estadistico, ponderado = pond,
       asteriscos = asteriscos)
}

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
# `mostrar`: cuáles de las tres filas de la prueba salen («chi», «sig», «v»); cada una se puede quitar por separado.
# `asteriscos`: en los % horizontales, con qué se compara el % vertical de cada columna para marcar las casillas con
# *, ** o *** («resto», «total» o «no»; ver cruces_t_casillas).
# Las numéricas solo salen en los % verticales (media, desviación y prueba) y en las frecuencias (casos con dato).
cruces_tabla <- function(cubo, estadistico = "pct_col", ponderado = cubo$ponderado, cols = NULL, pruebas = NULL,
                         mostrar = NULL, asteriscos = "resto") {
  e <- cruces_estructura(cubo, estadistico, ponderado, cols, pruebas, mostrar, asteriscos)
  filas <- lapply(e$filas, function(f) {
    v <- cruces_formatear(f$valores, f$fmt)
    if (!is.null(f$fmt_tot)) v[1] <- cruces_formatear(f$valores[1], f$fmt_tot)
    if (!is.null(f$estrellas) && e$estadistico == "pct_row") v <- paste0(v, strrep("*", f$estrellas))
    c(f$etiqueta, v)
  })
  tab <- as.data.frame(do.call(rbind, filas), stringsAsFactors = FALSE)
  names(tab) <- c("Categoría", e$nombres)
  roles <- vapply(e$filas, function(f) f$rol, "")
  attr(tab, "cabeceras") <- which(roles == "cab")
  attr(tab, "cab_superior") <- e$cab_superior
  attr(tab, "roles") <- roles
  # casillas que difieren de la referencia (0 a 3 asteriscos de significación), para verlas en cursiva
  sig <- do.call(rbind, lapply(e$filas, function(f) c(0L, if (is.null(f$estrellas)) rep(0L, length(f$valores)) else as.integer(f$estrellas))))
  if (any(sig > 0)) {
    attr(tab, "sig_celdas") <- sig
    attr(tab, "sig_texto") <- if (identical(e$asteriscos, "total")) "Difiere del total" else "Difiere del resto de las columnas"
  }
  tab
}

# La nota que explica una tabla amplia: qué prueba lleva, qué significan las marcas y cómo se leen los % de cada tipo de variable.
cruces_notas <- function(cubo, estadistico = "pct_col", ponderado = cubo$ponderado, mostrar = NULL, asteriscos = "resto") {
  if (is.null(mostrar)) mostrar <- c("chi", "sig", "v")
  pond <- isTRUE(ponderado) && cubo$ponderado
  tipos <- vapply(cubo$filas, function(b) b$tipo, "")
  hay_mr <- any(tipos == "mr") || any(vapply(cubo$columnas, function(cc) cc$tipo, "") == "mr")
  trimws(paste0(
    if (estadistico == "pct_col" && length(mostrar)) paste0(
      "Prueba de cada variable de las filas con cada variable de las columnas: χ² de Pearson",
      if (pond) " (con ponderación, la p sale de la corrección de Rao-Scott)",
      if (any(tipos == "num")) " y, en las numéricas, ANOVA (F)", ". ",
      if ("sig" %in% mostrar) paste0("En Sig., * indica p < 0,05; .a: no se puede calcular; c: la frecuencia esperada mínima es menor que 1; ",
                                     "d: más del 20 % de las casillas tienen una frecuencia esperada menor que 5. "),
      if ("v" %in% mostrar) "V de Cramér (Eta en las numéricas): intensidad de la asociación, de 0 a 1. ",
      if (hay_mr) "Los conjuntos de respuesta múltiple no llevan χ². "),
    if (!identical(asteriscos, "no") && any(tipos != "num")) paste0(
      if (estadistico == "pct_row") "*, ** y *** (y la cursiva) indican" else "La cursiva indica",
      " que el % vertical de la columna en esa fila difiere del ",
      if (identical(asteriscos, "total")) "de la columna Total, tomado como valor de referencia"
      else "de las demás columnas juntas",
      " (prueba t; p < 0,05", if (estadistico == "pct_row") ", 0,01 y 0,001 para *, ** y ***",
      if (pond) "; con ponderación, con tamaños efectivos de muestra", "). "),
    if (!identical(asteriscos, "no") && any(tipos == "num") && estadistico == "pct_col") paste0(
      "En las numéricas, la media en cursiva difiere de la ",
      if (identical(asteriscos, "total")) "media total, tomada como valor de referencia" else "media de los demás casos",
      " (prueba t; p < 0,05). "),
    if (any(tipos == "num") && !estadistico %in% c("pct_col", "n"))
      "Las variables numéricas no salen en esta vista (solo en los % verticales y en las frecuencias). ",
    if (hay_mr) "En los conjuntos de respuesta múltiple los % son sobre los casos que responden al conjunto y suman más de 100 %. ",
    "La columna Total cuenta todos los casos con dato en la variable de las filas."))
}

# Un resultado de Explorar (con la forma de los demás: title, subtitle, table, stats, plot) para una tabla amplia.
# `cubo`: el cálculo ya hecho (la pantalla lo guarda para no repetirlo al cambiar de estadístico o de columnas visibles).
explore_cruces <- function(d, filas, columnas, weight = NULL, estadistico = "pct_col", cols = NULL, ponderado = TRUE,
                           orden = "original", finales = TRUE, ordinales = FALSE, cubo = NULL, mostrar = NULL,
                           asteriscos = "resto") {
  if (is.null(mostrar)) mostrar <- c("chi", "sig", "v")
  if (is.null(cubo)) cubo <- cruces_calcular(d, filas, columnas, weight, orden, finales, ordinales)
  pond <- isTRUE(ponderado) && cubo$ponderado
  tab <- cruces_tabla(cubo, estadistico, pond, cols, mostrar = mostrar, asteriscos = asteriscos)
  k <- function(n, s, p) paste(n, if (n == 1) s else p)
  stats <- cruces_notas(cubo, estadistico, pond, mostrar, asteriscos)
  list(title = paste0("Cruce de ", k(length(cubo$filas), "variable", "variables"), " en filas por ",
                      k(length(cubo$columnas), "variable", "variables"), " en columnas"),
       subtitle = paste0(cruces_estadisticos[[estadistico]], " · ", fmt_int(round(if (pond) cubo$bases$total_w else cubo$bases$total_sp)),
                         " casos", if (pond) " · ponderado" else if (cubo$ponderado) " · sin ponderar"),
       table = tab, stats = stats, plot = NULL, kind = "cruces", cubo = cubo, cabeceras = attr(tab, "cabeceras"))
}

# Columnas de categorías (sin contar el Total) que caben en la pantalla; más de estas hay que verlas por partes.
cruces_max_columnas <- 8L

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

# Tabla plana para el CSV: una fila de cabecera (cada columna se llama «Variable: categoría»), la variable de fila
# repetida en cada fila y sin las filas de encabezado de bloque. Lleva todas las variables de columna.
cruces_plana <- function(cubo, estadistico = "pct_col", ponderado = cubo$ponderado, mostrar = NULL, asteriscos = "resto") {
  tab <- cruces_tabla(cubo, estadistico, ponderado, mostrar = mostrar, asteriscos = asteriscos)
  roles <- attr(tab, "roles"); sup <- attr(tab, "cab_superior")
  bloque <- character(length(roles)); actual <- "Todos los casos"
  for (i in seq_along(roles)) { if (roles[i] == "cab") actual <- tab[[1]][i]; bloque[i] <- actual }
  nom <- names(tab)
  for (k in seq_len(nrow(sup))[-1]) nom[sup$desde[k]:sup$hasta[k]] <- paste0(sup$texto[k], ": ", nom[sup$desde[k]:sup$hasta[k]])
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
  cruces_calcular(d, spec$filas, spec$columnas, weight = spec$weight, orden = spec$orden %||% "original",
                  finales = !isFALSE(spec$finales), ordinales = isTRUE(spec$ordinales))
}

# Cuántas columnas de categorías (u opciones, si es un conjunto múltiple) tiene una variable de columna.
cruces_n_categorias <- function(d, v) {
  if (startsWith(v, "mr:")) return(tryCatch(ncol(mr_incidences(d, mr_find(d, v))), error = function(e) 0L))
  if (v %in% names(d) && is.factor(d[[v]])) nlevels(d[[v]]) else 0L
}

# Excel de una tabla amplia (el modelo de docs/ejemplo.xlsx) ---------------------------------------------------
#
# Una pestaña por vista. Cada una lleva la cabecera de dos filas (la variable de columna combinada sobre sus
# categorías; Total combinado hacia abajo), los paneles inmovilizados (cabecera y primera columna), un bloque por
# variable de fila separado por una línea en blanco, números de verdad con su formato (los % en puntos, como el
# modelo: 49,3 y no 49,3 %) y las filas de la prueba que se hayan elegido (`mostrar`). Lleva TODAS las variables
# de columna, no solo las que se ven en pantalla.

cruces_titulos <- c(pct_col = "% VERTICAL", pct_row = "% HORIZONTAL", pct_tot = "% TOTAL", n = "FRECUENCIAS")

# Las pestañas de un libro: lista de list(nombre, estadistico, ponderado). Con variable de peso, cada vista va
# ponderada y sin ponderar («s.p.»); sin ella, solo una vez.
cruces_hojas <- function(cubo) {
  vistas <- c("%Vertical" = "pct_col", "%Horizontal" = "pct_row", "%Total" = "pct_tot", "Frecuencias" = "n")
  unlist(lapply(seq_along(vistas), function(k) {
    h <- list(list(nombre = names(vistas)[k], estadistico = vistas[[k]], ponderado = cubo$ponderado))
    if (cubo$ponderado) h[[2]] <- list(nombre = paste(names(vistas)[k], "s.p."), estadistico = vistas[[k]], ponderado = FALSE)
    h
  }), recursive = FALSE)
}

cruces_hoja_xlsx <- function(wb, nombre, e, tc, notas = character(), con_peso = FALSE) {
  openxlsx::addWorksheet(wb, nombre)
  nc <- length(e$nombres) + 1L                                 # columnas de la tabla: etiqueta, Total y categorías
  roles <- vapply(e$filas, function(f) f$rol, "")
  pos <- 2L + seq_along(roles) + cumsum(roles == "cab")         # fila de la hoja de cada fila de la tabla (línea en blanco antes de cada bloque)
  ultima <- max(pos)
  sup <- e$cab_superior
  hay_prueba <- any(roles %in% c("chi", "sig", "v"))
  # con asteriscos (% horizontales), cada categoría ocupa dos columnas: el número y, al lado, sus asteriscos; así los
  # números quedan alineados a la derecha. xcol: columna de la hoja de cada columna de la tabla.
  con_ast <- e$estadistico == "pct_row" && !identical(e$asteriscos, "no") &&
    any(vapply(e$filas, function(f) !is.null(f$estrellas) && any(f$estrellas > 0), TRUE))
  xcol <- if (con_ast) c(1L, 2L, 3L + 2L * (seq_len(max(nc - 2L, 0L)) - 1L))[seq_len(nc)] else seq_len(nc)
  ncx <- max(xcol) + if (con_ast && nc > 2) 1L else 0L
  extra <- if (con_ast) 1L else 0L
  titulo <- paste0(cruces_titulos[[e$estadistico]], if (hay_prueba) " con estadísticos",
                   if (con_peso) if (e$ponderado) " · ponderado" else " · sin ponderar")

  # cabecera de dos filas
  openxlsx::writeData(wb, nombre, titulo, startRow = 1, startCol = 1)
  openxlsx::mergeCells(wb, nombre, cols = 1, rows = 1:2)
  for (k in seq_len(nrow(sup))) {
    a <- xcol[sup$desde[k]]; b <- xcol[sup$hasta[k]] + if (k > 1) extra else 0L
    openxlsx::writeData(wb, nombre, if (k == 1) "Total" else sup$texto[k], startRow = 1, startCol = a)
    if (k == 1) openxlsx::mergeCells(wb, nombre, cols = a, rows = 1:2)
    else if (b > a) openxlsx::mergeCells(wb, nombre, cols = a:b, rows = 1)
  }
  for (j in seq_along(e$nombres)[-1]) {
    openxlsx::writeData(wb, nombre, e$nombres[j], startRow = 2, startCol = xcol[j + 1L])
    if (extra) openxlsx::mergeCells(wb, nombre, cols = xcol[j + 1L] + 0:1, rows = 2)
  }
  openxlsx::addStyle(wb, nombre, openxlsx::createStyle(textDecoration = "bold", fgFill = tc$head, fontColour = tc$head_text,
                       halign = "center", valign = "center", wrapText = TRUE, border = "bottom"),
                     rows = 1:2, cols = 1:ncx, gridExpand = TRUE)
  openxlsx::addStyle(wb, nombre, openxlsx::createStyle(halign = "left"), rows = 1:2, cols = 1, gridExpand = TRUE, stack = TRUE)

  # cuerpo: etiquetas y valores (los % en puntos; el Total, con su formato si es distinto)
  for (i in seq_along(e$filas)) {
    f <- e$filas[[i]]
    openxlsx::writeData(wb, nombre, f$etiqueta, startRow = pos[i], startCol = 1)
    v <- f$valores
    if (f$fmt != "txt") {
      v <- as.numeric(v); v[!is.finite(v)] <- NA_real_
      if (f$fmt == "pct") { esc <- rep(100, length(v)); if (identical(f$fmt_tot, "int")) esc[1] <- 1; v <- v * esc }
    }
    if (f$rol == "cab") next
    for (j in seq_along(v)) {                                   # los valores, en su columna (con asteriscos, saltando la de las estrellas)
      if (!con_ast) break
      openxlsx::writeData(wb, nombre, v[j], startRow = pos[i], startCol = xcol[j + 1L], colNames = FALSE)
    }
    if (!con_ast) openxlsx::writeData(wb, nombre, rbind(v), startRow = pos[i], startCol = 2, colNames = FALSE)
  }
  vcols <- xcol[-1]                                             # columnas de la hoja con valores
  formatos <- c(int = "#,##0", pct = "#,##0.0", dec = "#,##0.00", stat = "#,##0.00", stat3 = "0.000")
  for (fm in names(formatos)) {
    filas_fm <- pos[vapply(e$filas, function(f) f$fmt == fm && f$rol != "cab", TRUE)]
    if (length(filas_fm)) openxlsx::addStyle(wb, nombre, openxlsx::createStyle(numFmt = formatos[[fm]]),
                                             rows = filas_fm, cols = vcols, gridExpand = TRUE)
  }
  ft <- pos[vapply(e$filas, function(f) !is.null(f$fmt_tot) && f$rol != "cab", TRUE)]
  if (length(ft)) openxlsx::addStyle(wb, nombre, openxlsx::createStyle(numFmt = formatos[["int"]]), rows = ft, cols = 2,
                                     gridExpand = TRUE, stack = TRUE)
  # estrellas: una columna al lado de cada categoría, con el texto alineado a la izquierda
  if (con_ast) {
    for (j in seq_len(nc)[-(1:2)]) {
      est <- vapply(e$filas, function(f) if (is.null(f$estrellas) || f$estrellas[j - 1L] == 0) NA_character_ else strrep("*", f$estrellas[j - 1L]), "")
      if (any(!is.na(est))) {
        col <- rep(NA_character_, ultima - 2L); col[pos - 2L] <- est
        openxlsx::writeData(wb, nombre, col, startRow = 3, startCol = xcol[j] + 1L, colNames = FALSE)
      }
    }
    openxlsx::addStyle(wb, nombre, openxlsx::createStyle(halign = "left", textDecoration = "bold"),
                       rows = 3:ultima, cols = xcol[-(1:2)] + 1L, gridExpand = TRUE, stack = TRUE)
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
                                        rows = 1:ultima, cols = c(2, xcol[sup$desde[-1]]), gridExpand = TRUE, stack = TRUE)
  openxlsx::setColWidths(wb, nombre, 1, min(60, max(24, max(nchar(vapply(e$filas, function(f) f$etiqueta, ""))) + 2)))
  if (con_ast) {
    openxlsx::setColWidths(wb, nombre, 2, 13)
    openxlsx::setColWidths(wb, nombre, xcol[-(1:2)], 10)
    openxlsx::setColWidths(wb, nombre, xcol[-(1:2)] + 1L, 4)
  } else openxlsx::setColWidths(wb, nombre, 2:ncx, 13)
  openxlsx::freezePane(wb, nombre, firstActiveRow = 3, firstActiveCol = 3)
  # notas al pie
  notas <- notas[nzchar(notas)]
  if (length(notas)) openxlsx::writeData(wb, nombre, notas, startRow = ultima + 2, startCol = 1)
  invisible(nombre)
}

export_cruces_xlsx <- function(cubo, file, mostrar = NULL, pal = NULL, hojas = NULL, asteriscos = "resto") {
  tc <- table_colors(pal)
  wb <- openxlsx::createWorkbook()
  for (h in hojas %||% cruces_hojas(cubo)) {
    e <- cruces_estructura(cubo, h$estadistico, h$ponderado, mostrar = mostrar, asteriscos = asteriscos)
    notas <- c(paste0(cruces_estadisticos[[h$estadistico]], " · ", fmt_int(round(if (e$ponderado) cubo$bases$total_w else cubo$bases$total_sp)),
                      " casos", if (e$ponderado) " · ponderado" else if (cubo$ponderado) " · sin ponderar"),
               cruces_notas(cubo, h$estadistico, e$ponderado, mostrar, asteriscos))
    cruces_hoja_xlsx(wb, h$nombre, e, tc, notas, con_peso = cubo$ponderado)
  }
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
}
