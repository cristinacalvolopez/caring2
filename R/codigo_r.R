# «Código R» de las tablas y los gráficos del paso Tablas -------------------------------------------
# El script va después del de preparación (que deja `datos` y `conjuntos`) y no necesita caring2: lleva las
# funciones que usa. Las de las pruebas estadísticas son las mismas que usa la pantalla, copiadas tal cual;
# las de montar las tablas son versiones cortas (r_tablas) que las pruebas comparan casilla a casilla con las de
# la aplicación.

# Funciones que se copian al script ----------------------------------------------------------------
r_tablas <- local({
  tabla_frecuencias <- function(x, peso) {
    n <- unname(vapply(levels(x), function(l) sum(peso[!is.na(x) & x == l]), numeric(1)))
    perdidos <- sum(peso[is.na(x)])
    total <- sum(n) + perdidos
    fila <- function(cat, n, p, pv) data.frame(Categoría = cat, n = round(n, 1), `%` = p, `% válido` = pv, check.names = FALSE)
    t <- fila(levels(x), n, fmt_pct(n / total), fmt_pct(n / sum(n)))
    if (perdidos > 0) t <- rbind(t, fila("Perdidos", perdidos, fmt_pct(perdidos / total), ""))
    rbind(t, fila("Total", total, fmt_pct(1), ""))
  }

  tabla_numerica <- function(x, peso) {
    ok <- !is.na(x)
    q <- wq(x, peso, c(0.25, 0.5, 0.75))
    data.frame(
      Estadístico = c("Casos válidos", "Perdidos", "Media", "Mediana", "Desviación típica",
                      "Mínimo", "Percentil 25", "Percentil 75", "Máximo"),
      Valor = c(fmt_int(sum(ok)), fmt_int(sum(!ok)), fmt_num(sum(peso[ok] * x[ok]) / sum(peso[ok])), fmt_num(q[2]),
                fmt_num(wsd(x, peso)), fmt_num(min(x, na.rm = TRUE)), fmt_num(q[1]), fmt_num(q[3]), fmt_num(max(x, na.rm = TRUE))))
  }

  # m: matriz 0/1 casos × opciones (NA: el caso no cuenta en esa opción); extras: «Ninguno» y «NS/NC»
  tabla_conjunto <- function(m, peso, extras = character(), por_opcion = FALSE) {
    ok <- rowSums(!is.na(m)) > 0
    x <- m[ok, , drop = FALSE]
    n <- colSums(x * peso[ok], na.rm = TRUE)
    casos <- sum(peso[ok])
    pct_casos <- n / colSums((!is.na(x)) * peso[ok])
    respuestas <- sum(n[!colnames(m) %in% extras])
    t <- data.frame(Opción = colnames(m), n = fmt_int(n), `% de casos` = fmt_pct(pct_casos),
                    `% de respuestas` = ifelse(colnames(m) %in% extras, "–", fmt_pct(n / respuestas)), check.names = FALSE)
    rbind(t, data.frame(Opción = "Total", n = fmt_int(respuestas), `% de casos` = if (por_opcion) "–" else fmt_pct(respuestas / casos),
                        `% de respuestas` = fmt_pct(1), check.names = FALSE))
  }

  # Varias variables en una tabla. vars: lista con nombre; cada una un factor, una numérica o una matriz 0/1
  tabla_conjunta <- function(vars, peso, perdidos = TRUE, totales = FALSE, listwise = FALSE, extras = list()) {
    if (listwise) {
      valido <- Reduce(`&`, lapply(vars, function(x) if (is.matrix(x)) rowSums(!is.na(x)) > 0 else !is.na(x)))
      peso <- ifelse(valido, peso, 0)
    }
    fila <- function(cat, n = "", a = "", b = "") data.frame(Categoría = cat, n = n, `% / Media` = a,
                                                             `% válido / Desv. típica` = b, check.names = FALSE)
    do.call(rbind, lapply(names(vars), function(v) {
      x <- vars[[v]]
      if (is.matrix(x)) {
        ok <- rowSums(!is.na(x)) > 0
        y <- x[ok, , drop = FALSE]
        n <- colSums(y * peso[ok], na.rm = TRUE)
        nas <- sum(peso[!ok]); total <- sum(peso[ok]) + nas
        t <- fila(colnames(x), fmt_int(n), fmt_pct(n / total), fmt_pct(n / colSums((!is.na(y)) * peso[ok])))
      } else if (is.factor(x)) {
        n <- unname(vapply(levels(x), function(l) sum(peso[!is.na(x) & x == l]), numeric(1)))
        nas <- sum(peso[is.na(x)]); total <- sum(n) + nas
        t <- fila(levels(x), fmt_int(n), fmt_pct(n / total), fmt_pct(n / sum(n)))
      } else {
        ok <- !is.na(x)
        nas <- sum(peso[!ok]); n <- sum(peso[ok]); total <- n + nas
        t <- fila("Media y desv. típica", fmt_int(n), fmt_num(if (n > 0) sum(peso[ok] * x[ok]) / n else NA_real_), fmt_num(wsd(x, peso)))
      }
      if (nas > 0 && perdidos) t <- rbind(t, fila("Perdidos", fmt_int(nas), fmt_pct(nas / total)))
      if (totales) t <- rbind(t, fila("Total", fmt_int(total), fmt_pct(1)))
      rbind(fila(v), t)
    }))
  }

  # Une por columnas las matrices de cada variable de columna
  unlist_filas <- function(l) do.call(cbind, l)

  # m: texto de las casillas; marcas: asteriscos con signo (−3 a 3)
  con_marcas <- function(m, marcas) { m[] <- paste0(m, strrep("*", abs(marcas))); m }

  # Las matrices que piden las pruebas de cada casilla. R y C: matrices 0/1 de filas y columnas (NA: fuera de la base)
  bases_cruce <- function(R, C, peso) {
    k <- peso * (rowSums(!is.na(R)) > 0 & rowSums(!is.na(C)) > 0)
    ER <- 1 * !is.na(R); EC <- 1 * !is.na(C)
    R[is.na(R)] <- 0; C[is.na(C)] <- 0
    p <- function(a, b, w) crossprod(a * w, b)
    list(n_w = p(R, C, k), m_col_w = p(ER, C, k), m_row_w = p(R, EC, k), m_tot_w = p(ER, EC, k),
         m_col_w2 = p(ER, C, k^2), m_tot_w2 = p(ER, EC, k^2), base_tot_w = sum(k), base_tot_w2 = sum(k^2))
  }

  indicadora <- function(f) {
    z <- 1 * outer(as.integer(f), seq_len(nlevels(f)), "==")
    colnames(z) <- levels(f)
    z
  }

  # Marcas (asteriscos con signo) de las casillas. contra: "resto" o "total"; en «total», `ref` es el valor de
  # referencia de cada fila (porcentajes verticales). Sobre el total, residuos de Haberman.
  marcas_casillas <- function(R, C, peso, estadistico, contra, ref = NULL) {
    cr <- bases_cruce(R, C, peso)
    if (estadistico == "pct_tot") return(con_signo(cruces_haberman(cr, TRUE)))
    if (contra == "total" && estadistico == "pct_row") {       # la misma cuenta con la tabla traspuesta
      tr <- bases_cruce(C, R, peso)
      return(t(con_signo(cruces_t_casillas(tr, NULL, NULL, TRUE, "total", t(cr$m_col_w / cr$m_tot_w)))))
    }
    con_signo(cruces_t_casillas(cr, NULL, NULL, TRUE, contra,
                                if (contra == "total") matrix(ref, nrow(cr$n_w), ncol(cr$n_w))))
  }

  # Dos variables categóricas: `a` en filas y `b` en columnas
  tabla_cruzada <- function(a, b, peso, pct = "col", frecuencias = FALSE, contra = "resto", asteriscos = TRUE, nombre = "") {
    ct <- xtabs(peso ~ a + b)
    n <- sum(ct); rs <- rowSums(ct); cs <- colSums(ct)
    prop <- switch(pct, col = sweep(ct, 2, cs, "/"), row = sweep(ct, 1, rs, "/"), ct / n)
    casilla <- function(p, n) if (frecuencias) paste0(fmt_pct(p), " (", fmt_int(n), ")") else fmt_pct(p)
    m <- matrix(casilla(prop, ct), nrow(ct), dimnames = dimnames(ct))
    if (pct == "col") {
      m <- cbind(m, Total = casilla(rs / n, rs))
      m <- rbind(m, Total = casilla(rep(1, ncol(m)), c(cs, n)))
      if (!frecuencias) m <- rbind(m, n = fmt_int(c(cs, n)))
    } else if (pct == "row") {
      m <- cbind(m, Total = casilla(rep(1, nrow(ct)), rs))
      m <- rbind(m, Total = c(casilla(cs / n, cs), casilla(1, n)))
      if (!frecuencias) m <- cbind(m, n = fmt_int(c(rs, n)))
    } else {
      m <- cbind(m, Total = casilla(rs / n, rs))
      m <- rbind(m, Total = c(casilla(cs / n, cs), casilla(1, n)))
    }
    if (contra != "no") {
      marcas <- marcas_casillas(indicadora(a), indicadora(b), peso, paste0("pct_", c(col = "col", row = "row", total = "tot")[[pct]]),
                                contra, rs / n)
      if (asteriscos) m[seq_len(nrow(ct)), seq_len(ncol(ct))] <- con_marcas(m[seq_len(nrow(ct)), seq_len(ncol(ct)), drop = FALSE], marcas)
    }
    t <- data.frame(rownames(m), m, row.names = NULL, check.names = FALSE)
    names(t)[1] <- nombre
    t
  }

  # Marcas de las medias de `x` en cada columna de la matriz 0/1 `C` frente a los demás casos o al total
  marcas_medias <- function(x, C, peso, contra, total = NULL) {
    ok <- !is.na(x) & rowSums(!is.na(C)) > 0
    resumen <- function(s) c(cruces_resumen_num(x[s], peso[s]), n2 = sum(peso[s]^2))
    por <- function(f) lapply(seq_len(ncol(C)), function(j) resumen(ok & !is.na(C[, j]) & f(C[, j])))
    junta <- function(l) stats::setNames(lapply(names(l[[1]]), function(k) vapply(l, `[[`, numeric(1), k)), names(l[[1]]))
    en <- junta(por(function(z) z == 1))
    cr <- c(en, list(base_col_w2 = en$n2, resto = junta(por(function(z) z == 0))))
    todos <- !is.na(x)
    stats::setNames(con_signo(cruces_t_medias(cr, total %||% cruces_resumen_num(x[todos], peso[todos]), TRUE, contra)), colnames(C))
  }

  # Una numérica `x` en cada grupo de `g`
  tabla_grupos <- function(x, g, peso, contra = "resto", asteriscos = TRUE, nombre = "") {
    t <- do.call(rbind, lapply(levels(g), function(l) {
      s <- g == l
      data.frame(Grupo = l, n = fmt_int(sum(s)), Media = fmt_num(sum(peso[s] * x[s]) / sum(peso[s])),
                 Mediana = fmt_num(wq(x[s], peso[s], 0.5)), `Desv. típica` = fmt_num(wsd(x[s], peso[s])), check.names = FALSE)
    }))
    if (contra != "no" && asteriscos && nlevels(g) > 1) t$Media <- con_marcas(t$Media, marcas_medias(x, indicadora(g), peso, contra))
    names(t)[1] <- nombre
    t
  }

  tabla_correlacion <- function(x, y) {
    p <- suppressWarnings(cor.test(x, y))
    s <- suppressWarnings(cor.test(x, y, method = "spearman", exact = FALSE))
    data.frame(Medida = c("Correlación de Pearson (r)", "Correlación de Spearman (ρ)", "Casos"),
               Valor = c(fmt_num(p$estimate, 3), fmt_num(s$estimate, 3), fmt_int(length(x))),
               p = c(fmt_p(p$p.value), fmt_p(s$p.value), ""))
  }

  # Un conjunto `m` (filas) según una categórica `g`
  tabla_conjunto_grupos <- function(m, g, peso, frecuencias = FALSE, contra = "resto", asteriscos = TRUE, ref = NULL, nombre = "") {
    X <- m; E <- !is.na(X); X[!E] <- 0
    por_grupo <- function(M) matrix(sapply(levels(g), function(l) colSums(M[g == l, , drop = FALSE] * peso[g == l])),
                                    ncol(M), dimnames = list(colnames(M), levels(g)))
    n <- por_grupo(X)
    casilla <- function(p, n) if (frecuencias) paste0(fmt_pct(p), " (", fmt_int(n), ")") else fmt_pct(p)
    t <- matrix(casilla(n / por_grupo(E * 1), n), nrow(n), dimnames = dimnames(n))
    if (contra != "no" && asteriscos) t <- con_marcas(t, marcas_casillas(m, indicadora(g), peso, "pct_col", contra,
                                                                          ref %||% (colSums(X * peso) / colSums(E * peso))))
    t <- cbind(t, Total = casilla(colSums(X * peso) / colSums(E * peso), colSums(X * peso)))
    t <- rbind(t, `Casos (n)` = fmt_int(c(tapply(peso, g, sum), sum(peso))))
    t <- data.frame(rownames(t), t, row.names = NULL, check.names = FALSE)
    names(t)[1] <- nombre
    t
  }

  # Una numérica `x` en quienes marcan cada opción de `m`
  tabla_conjunto_numerica <- function(m, x, peso, contra = "resto", asteriscos = TRUE, total = NULL, nombre = "") {
    t <- do.call(rbind, lapply(seq_len(ncol(m)), function(j) {
      si <- !is.na(m[, j]) & m[, j] == 1; no <- !is.na(m[, j]) & m[, j] == 0
      data.frame(opcion = colnames(m)[j], n = fmt_int(sum(si)),
                 Media = fmt_num(if (any(si)) sum(peso[si] * x[si]) / sum(peso[si]) else NA_real_),
                 Mediana = fmt_num(wq(x[si], peso[si], 0.5)), `Desv. típica` = fmt_num(wsd(x[si], peso[si])),
                 `Media de quienes no la marcan` = fmt_num(if (any(no)) sum(peso[no] * x[no]) / sum(peso[no]) else NA_real_),
                 check.names = FALSE)
    }))
    if (contra != "no" && asteriscos) t$Media <- con_marcas(t$Media, marcas_medias(x, m, peso, contra, total))
    t <- rbind(t, data.frame(opcion = "Total", n = fmt_int(length(x)), Media = fmt_num(sum(peso * x) / sum(peso)),
                             Mediana = fmt_num(wq(x, peso, 0.5)), `Desv. típica` = fmt_num(wsd(x, peso)),
                             `Media de quienes no la marcan` = "", check.names = FALSE))
    names(t)[1] <- nombre
    t
  }

  # Dos conjuntos: entre quienes marcan cada opción de `a` (filas), el % que marca cada una de `b`
  tabla_dos_conjuntos <- function(a, b, peso, frecuencias = FALSE, contra = "resto", asteriscos = TRUE, nombre = "") {
    A <- a; B <- b; EB <- 1 * !is.na(B)
    A[is.na(A)] <- 0; B[is.na(B)] <- 0
    n <- t(A * peso) %*% B
    pct <- n / (t(A * peso) %*% EB); pct[!is.finite(pct)] <- 0
    casilla <- function(p, n) if (frecuencias) paste0(fmt_pct(p), " (", fmt_int(n), ")") else fmt_pct(p)
    t <- matrix(casilla(pct, n), nrow(pct), dimnames = list(colnames(a), colnames(b)))
    if (contra != "no" && asteriscos) t <- con_marcas(t, marcas_casillas(a, b, peso, "pct_row", contra))
    t <- cbind(t, `Casos (n)` = fmt_int(colSums(A * peso)))
    t <- rbind(t, Total = c(casilla(colSums(B * peso) / colSums(EB * peso), colSums(B * peso)), fmt_int(sum(peso))))
    t <- data.frame(rownames(t), t, row.names = NULL, check.names = FALSE)
    names(t)[1] <- nombre
    t
  }

  # Tabla amplia. filas y columnas: listas con nombre; cada variable es un factor, una matriz 0/1 (conjunto) o, solo
  # en filas, una numérica. estadistico: "pct_col", "pct_row", "pct_tot" o "n". control: un factor o NULL;
  # todos: dónde va el bloque de todos los casos ("no", "izq" o "der"). visibles: variables de columna que se muestran.
  # pestana: con variable de control, solo el bloque de esa categoría (o "Todos").
  tabla_amplia <- function(filas, columnas, peso, ponderado, estadistico = "pct_col", contra = "resto", asteriscos = TRUE,
                           mostrar = c("chi", "sig", "v"), visibles = names(columnas), control = NULL, todos = "no",
                           pestana = NULL, medio = FALSE) {
    if (!ponderado) peso <- rep(1, length(peso))
    valida <- function(x) if (is.matrix(x)) rowSums(!is.na(x)) > 0 else !is.na(x)
    matriz <- function(x) if (is.matrix(x)) x else indicadora(x)
    recorte <- function(l, s) lapply(l, function(x) if (is.matrix(x)) x[s, , drop = FALSE] else x[s])
    bloque <- function(s) list(filas = recorte(filas, s), columnas = recorte(columnas, s), peso = peso[s])
    con_inter <- FALSE                                       # ¿se ven las pruebas de interacción?
    solo_inter <- FALSE                                      # ¿y son las únicas?
    if (is.null(control)) {
      bloques <- list(bloque(rep(TRUE, length(peso))))
    } else {
      con <- !is.na(control)
      niveles <- levels(droplevels(control))
      capas <- stats::setNames(lapply(niveles, function(l) bloque(con & control == l)), niveles)
      entero <- list(Todos = bloque(con))
      if (is.null(pestana)) {
        bloques <- switch(todos, izq = c(entero, capas), der = c(capas, entero), capas)
        con_inter <- todos != "no"
      } else if (pestana == "Todos") {
        bloques <- entero
        con_inter <- solo_inter <- TRUE
      } else bloques <- capas[pestana]
    }
    con_base <- function(f) any(vapply(bloques, function(b) {
      v <- valida(b$filas[[f]])
      abs(sum(b$peso[v]) - sum(b$peso)) > 1e-8 || any(!v)
    }, TRUE))

    # la prueba de interacción: ¿la relación es igual en todas las categorías de control?
    interaccion <- function(f, cv) {
      partes <- lapply(capas, function(b) {
        x <- b$filas[[f]]; C <- matriz(b$columnas[[cv]])
        if (is.factor(x) || is.matrix(x)) return(c(bases_cruce(matriz(x), C, b$peso), list(mismas = f == cv)))
        v <- valida(x) & valida(b$columnas[[cv]])
        r <- function(s) c(cruces_resumen_num(x[s], b$peso[s]), n2 = sum(b$peso[s]^2))
        junta <- function(z) {
          l <- lapply(seq_len(ncol(C)), function(j) r(v & !is.na(C[, j]) & C[, j] == z))
          stats::setNames(lapply(names(l[[1]]), function(k) vapply(l, `[[`, numeric(1), k)), names(l[[1]]))
        }
        en <- junta(1)
        c(en, list(base_col_w2 = en$n2, resto = junta(0)))
      })
      x <- filas[[f]]
      global <- !is.matrix(x) && !is.matrix(columnas[[cv]]) && f != cv
      if (is.factor(x) || is.matrix(x)) cruces_int_cat(partes, TRUE, global, medio) else cruces_int_num(partes, TRUE, global)
    }

    f_int <- function(v) cruces_formatear(v, "int")
    f_pct <- function(v) cruces_formatear(v, "pct")
    f_dec <- function(v) cruces_formatear(v, "dec")
    horiz <- estadistico == "pct_row"
    hay_prueba <- estadistico == "pct_col" && any(vapply(columnas[visibles], function(x) !is.matrix(x), TRUE))

    uno <- function(b, es_todos) {
      dos <- !(con_inter && es_todos)                        # ¿lleva aquí las pruebas y marcas de dos variables?
      tam <- vapply(visibles, function(cv) ncol(matriz(b$columnas[[cv]])), 1L)
      ini <- cumsum(c(2L, tam))[seq_along(tam)]              # primera columna de cada variable (la 1 es el Total)
      nc <- 1L + sum(tam)
      out <- list()
      fila <- function(etq, v = rep("", nc)) out[[length(out) + 1]] <<- c(etq, v)
      base_filas <- function(etq, val) {                      # casos: ponderados y, si hay pesos, sin ponderar
        for (p in if (ponderado) c(TRUE, FALSE) else TRUE) {
          w <- if (p) b$peso else rep(1, length(b$peso))
          tot <- sum(w[val])
          en <- unlist(lapply(visibles, function(cv) {
            C <- matriz(b$columnas[[cv]])
            n <- colSums(replace(C, is.na(C), 0) * (w * val))
            if (!horiz) return(n)
            todo <- columnas[[cv]]
            por_opcion <- is.matrix(todo) && any(is.na(todo[valida(todo), ]))
            n / if (por_opcion) colSums((!is.na(C)) * (w * val)) else tot
          }), use.names = FALSE)
          fila(paste0(etq, if (!p) " (sin ponderar)"), c(f_int(tot), if (horiz) f_pct(en) else f_int(en)))
        }
      }
      base_filas(if (horiz) "Todos los casos" else "Casos", rep(TRUE, length(b$peso)))
      prueba_fila <- function(etq, pr, que) {
        v <- rep("", nc)
        if (!is.null(pr)) v[ini] <- vapply(pr, function(z) if (is.null(z)) "" else switch(que,
          estad = cruces_formatear(as.numeric(z$statistic), "stat"), sig = cruces_sig_txt(z$p, z$marca),
          efecto = cruces_formatear(as.numeric(z$v), "stat3")), "")
        fila(etq, v)
      }
      for (f in names(b$filas)) {
        x <- b$filas[[f]]
        numerica <- !is.factor(x) && !is.matrix(x)
        if (numerica && !estadistico %in% c("pct_col", "n")) next
        fila(f)
        val <- valida(x)
        if (con_base(f)) base_filas("Base de esta variable", val)
        inter <- if (con_inter && es_todos && (contra != "no" || hay_prueba)) lapply(visibles, function(cv) interaccion(f, cv))
        dagas <- if (!is.null(inter) && contra != "no" && asteriscos) unlist_filas(lapply(inter, `[[`, "cel"))
        filas_inter <- function(nom) {
          if (!con_inter || !hay_prueba) return(invisible())
          pr <- if (!is.null(inter)) lapply(inter, `[[`, "global")
          if ("chi" %in% mostrar) prueba_fila(paste(nom, "de interacción"), pr, "estad")
          if ("sig" %in% mostrar) prueba_fila("Sig. de la interacción", pr, "sig")
        }
        if (numerica) {
          C <- lapply(b$columnas[visibles], matriz)
          en <- function(g) unlist(lapply(C, function(m) vapply(seq_len(ncol(m)), function(j) {
            s <- val & !is.na(m[, j]) & m[, j] == 1
            g(x[s], b$peso[s])
          }, numeric(1))), use.names = FALSE)
          if (estadistico == "n") { fila("Casos con dato", f_int(c(sum(b$peso[val]), en(function(y, w) sum(w))))); next }
          v <- f_dec(c(sum(b$peso[val] * x[val]) / sum(b$peso[val]), en(function(y, w) if (sum(w) > 0) sum(w * y) / sum(w) else NA_real_)))
          if (dos && contra != "no" && asteriscos)
            v[-1] <- con_marcas(v[-1], unlist(lapply(C, function(m) marcas_medias(x, m, b$peso, contra)), use.names = FALSE))
          if (!is.null(dagas)) v[-1] <- paste0(v[-1], strrep("†", dagas))
          fila("Media", v)
          fila("Desv. típica", f_dec(c(wsd(x[val], b$peso[val]), en(function(y, w) wsd(y, w)))))
          if (hay_prueba && !solo_inter) {
            pr <- if (dos) lapply(visibles, function(cv) if (!is.matrix(columnas[[cv]])) {
              s <- val & valida(b$columnas[[cv]])
              cruces_anova(x[s], b$columnas[[cv]][s], if (ponderado) b$peso[s])
            })
            if ("chi" %in% mostrar) prueba_fila("F (ANOVA)", pr, "estad")
            if ("sig" %in% mostrar) prueba_fila("Sig.", pr, "sig")
            if ("v" %in% mostrar) prueba_fila("Eta", pr, "efecto")
          }
          filas_inter("F")
          next
        }
        R <- matriz(x)
        R0 <- replace(R, is.na(R), 0)
        tot <- colSums(R0 * (b$peso * val)); btot <- sum(b$peso[val])
        por_opcion <- is.matrix(filas[[f]]) && any(is.na(filas[[f]][valida(filas[[f]]), ]))
        bfila <- if (por_opcion) colSums((!is.na(R)) * (b$peso * val)) else btot
        cr <- lapply(b$columnas[visibles], function(C) bases_cruce(R, matriz(C), b$peso))
        valores <- lapply(cr, function(z) switch(estadistico, n = z$n_w, pct_col = z$n_w / z$m_col_w,
                                                  pct_row = z$n_w / z$m_row_w, z$n_w / z$m_tot_w))
        total <- if (estadistico %in% c("n", "pct_row")) f_int(tot) else f_pct(tot / bfila)
        marcas <- if (dos && contra != "no" && asteriscos && !(contra == "total" && estadistico == "n"))
          unlist_filas(lapply(visibles, function(cv) {
            m <- marcas_casillas(R, matriz(b$columnas[[cv]]), b$peso, estadistico, contra, tot / bfila)
            if (f == cv) m * 0 else m
          }))
        columnas_valores <- unlist_filas(valores)
        for (i in seq_len(ncol(R))) {
          v <- if (estadistico == "n") f_int(columnas_valores[i, ]) else f_pct(columnas_valores[i, ])
          if (!is.null(marcas)) v <- con_marcas(v, marcas[i, ])
          if (!is.null(dagas)) v <- paste0(v, strrep("†", dagas[i, ]))
          fila(colnames(R)[i], c(total[i], v))
        }
        if (estadistico != "pct_col" && (is.factor(x) || estadistico == "n")) {
          bc <- unlist(lapply(visibles, function(cv) {
            C <- matriz(b$columnas[[cv]])
            s <- val & valida(b$columnas[[cv]])
            n <- colSums(replace(C, is.na(C), 0) * (b$peso * s))
            if (estadistico == "n") n else n / colSums((!is.na(C)) * (b$peso * s))
          }), use.names = FALSE)
          fila(if (is.factor(x)) "Total" else "Casos (n)",
               c(if (estadistico %in% c("n", "pct_row")) f_int(btot) else f_pct(1), if (estadistico == "n") f_int(bc) else f_pct(bc)))
        }
        if (hay_prueba && !solo_inter && is.factor(x)) {
          pr <- if (dos) lapply(visibles, function(cv) if (!is.matrix(columnas[[cv]])) {
            s <- val & valida(b$columnas[[cv]])
            cruces_prueba(x[s], b$columnas[[cv]][s], if (ponderado) b$peso[s], f == cv)
          })
          if ("chi" %in% mostrar) prueba_fila("χ²", pr, "estad")
          if ("sig" %in% mostrar) prueba_fila("Sig.", pr, "sig")
          if ("v" %in% mostrar) prueba_fila("V de Cramér", pr, "efecto")
        }
        if (is.factor(x)) filas_inter("χ²")
      }
      do.call(rbind, out)
    }

    nombres <- names(bloques) %||% ""
    partes <- lapply(seq_along(bloques), function(i) uno(bloques[[i]], nombres[i] == "Todos"))
    t <- partes[[1]]
    for (p in partes[-1]) t <- cbind(t, p[, -1, drop = FALSE])
    cabecera <- unlist(lapply(seq_along(bloques), function(i) {
      cols <- unlist(lapply(visibles, function(cv) paste0(cv, ": ", colnames(matriz(columnas[[cv]])))))
      paste0(if (length(bloques) > 1) paste0(nombres[i], " · "), c("Total", cols))
    }))
    t <- as.data.frame(t)
    names(t) <- c("Categoría", cabecera)
    t
  }

  environment()
})

# Escribir el script --------------------------------------------------------------------------------

# Funciones de la aplicación que se copian tal cual (no dependen de nada de caring2 salvo entre ellas)
r_copiadas <- c("chisq_w", "wq", "wsd", "fmt_p", "con_signo", "cruces_prueba", "cruces_resumen_num", "cruces_anova",
                "cruces_bases_casilla", "cruces_t_casillas", "cruces_haberman", "cruces_t_medias", "cruces_sig_txt",
                "cruces_formatear", "cruces_int_vacio", "cruces_int_tabla", "cruces_int_medias", "cruces_int_marca",
                "cruces_int_cat", "cruces_int_num")

r_formatos <- function() {
  en <- identical(idioma(), "en")
  c(paste0("fmt_num <- function(x, digits = 2) vapply(x, function(z) if (is.na(z)) \"—\" else\n",
           "  formatC(z, format = \"f\", digits = digits, decimal.mark = \"", if (en) "." else ",", "\", big.mark = ",
           if (en) "\",\"" else "if (abs(z) < 10000) \"\" else \".\"", "), \"\", USE.NAMES = FALSE)"),
    "fmt_int <- function(x) fmt_num(round(as.numeric(x)), 0)",
    "fmt_pct <- function(x, digits = 1) paste0(fmt_num(100 * x, digits), \"%\")")
}

# Definiciones de las funciones `raiz` y de todas las que usan, cada una después de las que necesita
r_funciones <- function(raiz) {
  dame <- function(n) if (exists(n, envir = r_tablas, inherits = FALSE)) get(n, envir = r_tablas) else get(n)
  conocidas <- c(ls(r_tablas), r_copiadas)
  hechas <- character()
  meter <- function(n) {
    if (n %in% hechas) return(invisible())
    f <- dame(n)
    if (is.function(f)) for (m in setdiff(intersect(all.names(body(f), unique = TRUE), conocidas), n)) meter(m)
    hechas <<- c(hechas, n)
  }
  for (n in raiz) meter(n)
  defs <- vapply(hechas, function(n) {
    f <- dame(n)
    paste0(n, " <- ", paste(deparse(if (is.function(f)) utils::removeSource(f) else f, width.cutoff = 100), collapse = "\n"))
  }, "")
  usa_fmt <- any(grepl("fmt_(num|int|pct)\\(", defs))
  c("# Funciones que usa este script",
    if (any(grepl("%||%", defs, fixed = TRUE))) "if (!exists(\"%||%\")) `%||%` <- function(a, b) if (is.null(a)) b else a",
    if (usa_fmt) r_formatos(), unname(defs), "")
}

r_texto <- function(x) paste(deparse(unname(x), width.cutoff = 100), collapse = "\n  ")
r_peso <- function(w) {
  if (length(w) && nzchar(w)) c(paste0("peso <- ", col(w)), "peso[is.na(peso)] <- 0")
  else "peso <- rep(1, nrow(datos))   # sin ponderar"
}
r_factor <- function(v, niveles) paste0("factor(", col(v), ", levels = ", r_texto(niveles), ")")
r_conjunto <- function(set, opciones) paste0("as.matrix(conjuntos[[", q(set), "]])[, ", r_texto(opciones), ", drop = FALSE]")

# Lo común a la tabla y al gráfico: las variables de la receta `sp`, ya preparadas, con las categorías en el orden en
# que se ven. Devuelve list(tipo, datos = líneas de código, ...).
r_preparar <- function(d, sp) {
  orden <- sp$orden %||% "original"; fin <- !isFALSE(sp$finales); ord <- isTRUE(sp$ordinales)
  w <- sp$weight %||% ""
  peso <- weights_of(d, w)
  es_mr <- function(v) startsWith(v, "mr:")
  nombre <- function(v) if (es_mr(v)) mr_label(mr_find(d, v)) else var_label(d, v)
  opciones <- function(v, ok, p = peso) {                      # opciones de un conjunto, en el orden en que se ven
    m <- mr_incidences(d, mr_find(d, v))
    extras <- attr(m, "extras")
    names(mr_reordenar(m[ok, , drop = FALSE], p[ok], orden, fin, extras))
  }
  validos <- function(v) mr_validos(mr_incidences(d, mr_find(d, v)))
  niveles <- function(v, con, ok) {                           # categorías presentes, en el orden en que se ven
    dd <- reordenar_categorias(d, con, w, orden, fin, ord)
    levels(droplevels(dd[[v]][ok]))
  }
  conj <- function(v, op) r_conjunto(sub("^mr:", "", v), op)
  v1 <- sp$v1; v2 <- sp$v2
  base <- r_peso(w)

  if (identical(sp$mode, "three") || identical(sp$mode, "two") && (length(sp$filas) > 1 || length(sp$columnas) > 1)) {
    cubo <- cruces_cubo_de_spec(d, sp)
    una <- function(v, b) {
      if (es_mr(v)) return(conj(v, b$niveles))
      if (identical(b$tipo, "num")) col(v) else r_factor(v, b$niveles)
    }
    lista <- function(bloques, nombre_lista) {
      etq <- make.unique(vapply(bloques, function(b) b$label, ""))
      list(etq = stats::setNames(etq, names(bloques)),
           codigo = c(paste0(nombre_lista, " <- list()"),
                      vapply(seq_along(bloques), function(i)
                        paste0(nombre_lista, "[[", q(etq[i]), "]] <- ", una(names(bloques)[i], bloques[[i]])), "")))
    }
    filas <- lista(cubo$filas, "filas"); columnas <- lista(cubo$columnas, "columnas")
    control <- if (!is.null(cubo$control)) paste0("control <- ", r_factor(cubo$control$var, levels(cruces_variable(
      d, cubo$control$var, peso, orden, fin, ord)$f)))
    return(list(tipo = "amplia", datos = c(base, filas$codigo, columnas$codigo, control), cubo = cubo,
                etq_columnas = columnas$etq))
  }
  if (identical(sp$mode, "two")) {
    if (es_mr(v1) && es_mr(v2)) {
      ok <- validos(v1) & validos(v2)
      return(list(tipo = "mrmr", v1 = nombre(v1), v2 = nombre(v2),
                  datos = c(base, paste0("a <- ", conj(v1, opciones(v1, ok))), paste0("b <- ", conj(v2, opciones(v2, ok))),
                            "ok <- rowSums(!is.na(a)) > 0 & rowSums(!is.na(b)) > 0   # responden a los dos conjuntos",
                            "a <- a[ok, , drop = FALSE]; b <- b[ok, , drop = FALSE]; peso <- peso[ok]")))
    }
    if (es_mr(v1) || es_mr(v2)) {
      set <- if (es_mr(v1)) v1 else v2
      otra <- if (es_mr(v1)) v2 else v1
      if (is.numeric(d[[otra]])) {
        ok <- validos(set) & !is.na(d[[otra]])
        return(list(tipo = "mrnum", v1 = nombre(set), v2 = nombre(otra),
                    datos = c(base, paste0("m <- ", conj(set, opciones(set, ok))), paste0("x <- ", col(otra)),
                              "todos <- !is.na(x)   # la media total cuenta a todos, también a quien no contesta el conjunto",
                              "total <- c(cruces_resumen_num(x[todos], peso[todos]))",
                              "ok <- rowSums(!is.na(m)) > 0 & todos",
                              "m <- m[ok, , drop = FALSE]; x <- x[ok]; peso <- peso[ok]")))
      }
      dd <- reordenar_categorias(d, otra, w, orden, fin, ord)
      ok <- validos(set) & !is.na(d[[otra]])
      return(list(tipo = "mrcat", v1 = nombre(set), v2 = nombre(otra),
                  datos = c(base, paste0("m <- ", conj(set, opciones(set, ok))),
                            paste0("g <- ", r_factor(otra, levels(droplevels(dd[[otra]][ok])))),
                            "con <- rowSums(!is.na(m)) > 0",
                            "# % de cada opción en todos los que contestan el conjunto (la referencia «total»)",
                            "ref <- colSums(replace(m, is.na(m), 0)[con, , drop = FALSE] * peso[con]) /",
                            "  colSums((!is.na(m))[con, , drop = FALSE] * peso[con])",
                            "ok <- con & !is.na(g)",
                            "m <- m[ok, , drop = FALSE]; g <- g[ok]; peso <- peso[ok]")))
    }
    x <- d[[v1]]; y <- d[[v2]]
    ok <- !is.na(x) & !is.na(y)
    if (is.factor(x) && is.factor(y)) {
      return(list(tipo = "catcat", v1 = nombre(v1), v2 = nombre(v2),
                  datos = c(base, paste0("a <- ", r_factor(v1, niveles(v1, c(v1, v2), ok))),
                            paste0("b <- ", r_factor(v2, niveles(v2, c(v1, v2), ok))),
                            "ok <- !is.na(a) & !is.na(b)", "a <- a[ok]; b <- b[ok]; peso <- peso[ok]")))
    }
    if (is.numeric(x) && is.numeric(y)) {
      return(list(tipo = "numnum", v1 = nombre(v1), v2 = nombre(v2),
                  datos = c(paste0("x <- ", col(v1)), paste0("y <- ", col(v2)),
                            "ok <- !is.na(x) & !is.na(y)", "x <- x[ok]; y <- y[ok]")))
    }
    vn <- if (is.numeric(x)) v1 else v2; vc <- if (is.numeric(x)) v2 else v1
    return(list(tipo = "numcat", v1 = nombre(vn), v2 = nombre(vc),
                datos = c(base, paste0("x <- ", col(vn)), paste0("g <- ", r_factor(vc, niveles(vc, c(v1, v2), ok))),
                          "ok <- !is.na(x) & !is.na(g)", "x <- x[ok]; g <- g[ok]; peso <- peso[ok]")))
  }
  if (length(sp$vars) > 1) {                                  # tabla conjunta
    vars <- unique(sp$vars[nzchar(sp$vars)])
    vars <- vars[vapply(vars, function(v) es_mr(v) || is.factor(d[[v]]) || is.numeric(d[[v]]), TRUE)]
    if (isTRUE(sp$listwise)) {
      valido <- Reduce(`&`, lapply(vars, function(v) if (es_mr(v)) validos(v) else !is.na(d[[v]])))
      peso <- ifelse(valido, peso, 0)
    }
    etq <- make.unique(vapply(vars, nombre, ""))
    extras <- unlist(lapply(vars[es_mr(vars)], function(v) attr(mr_incidences(d, mr_find(d, v)), "extras")))
    lineas <- vapply(seq_along(vars), function(i) {
      v <- vars[i]
      codigo <- if (es_mr(v)) {
        f <- mr_freq(d, mr_find(d, v), peso)
        op <- f$opcion
        if (orden %in% c("desc", "asc") && length(op) > 1) op <- op[orden_pos(f$n, orden, mr_nombres_orden(op, attr(f, "extras")), fin)]
        conj(v, op)
      } else if (is.factor(d[[v]])) {
        dd <- d[v]; dd$.peso <- peso
        r_factor(v, levels(reordenar_categorias(dd, v, ".peso", orden, fin, ord)[[v]]))
      } else col(v)
      paste0("variables[[", q(etq[i]), "]] <- ", codigo)
    }, "")
    return(list(tipo = "conjunta", datos = c(base, "variables <- list()", lineas)))
  }
  if (es_mr(v1)) {
    f <- mr_freq(d, mr_find(d, v1), peso)
    op <- f$opcion
    if (orden %in% c("desc", "asc") && length(op) > 1) op <- op[orden_pos(f$n, orden, mr_nombres_orden(op, attr(f, "extras")), fin)]
    return(list(tipo = "mr", v1 = nombre(v1), extras = intersect(attr(f, "extras"), op),
                por_opcion = identical(mr_find(d, v1)$base, "opcion"), datos = c(base, paste0("m <- ", conj(v1, op)))))
  }
  x <- d[[v1]]
  if (is.factor(x)) {
    lv <- levels(reordenar_categorias(d, v1, w, orden, fin, ord)[[v1]])
    return(list(tipo = "cat", v1 = nombre(v1), datos = c(base, paste0("x <- ", r_factor(v1, lv)))))
  }
  list(tipo = if (is.numeric(x)) "num" else "texto", v1 = nombre(v1), datos = c(base, paste0("x <- ", col(v1))))
}

r_cabecera <- function(que, sp) {
  usa_mr <- any(startsWith(as.character(unlist(sp[c("v1", "v2", "vars", "filas", "columnas")])), "mr:"))
  c(paste0("# ", que, " generado con caring2"),
    paste0("# Ejecuta antes el script de preparación de datos, que deja `datos`", if (usa_mr) " y `conjuntos`" else "", "."))
}

# Script que rehace la tabla que se ve a partir de su receta (`sp`)
codigo_tabla <- function(d, sp) {
  if (!is.null(sp$nombres)) {
    old <- options(caring.nombres = sp$nombres)
    on.exit(options(old))
  }
  p <- r_preparar(d, sp)
  pond <- length(sp$weight) && nzchar(sp$weight)
  contra <- sp$asteriscos %||% "resto"
  ast <- function(est) est %in% (sp$simbolos %||% cruces_vistas_ast)
  marcas <- function(est) paste0("contra = ", q(contra), ", asteriscos = ", ast(est))
  pct <- sp$pct %||% "col"
  frec <- isTRUE(sp$counts)
  llamada <- switch(p$tipo,
    cat = list("tabla_frecuencias", "tabla <- tabla_frecuencias(x, peso)"),
    num = list("tabla_numerica", "tabla <- tabla_numerica(x, peso)"),
    texto = list(character(), c("veces <- sort(table(x), decreasing = TRUE)",
                                "tabla <- head(data.frame(Valor = names(veces), n = as.integer(veces)), 30)")),
    mr = list("tabla_conjunto", paste0("tabla <- tabla_conjunto(m, peso, extras = ", r_texto(as.character(p$extras)),
                                       ", por_opcion = ", p$por_opcion, ")")),
    conjunta = list("tabla_conjunta", paste0("tabla <- tabla_conjunta(variables, peso, perdidos = ",
                    !isFALSE(sp$perdidos %||% sp$perdidos_num), ", totales = ", isTRUE(sp$totales), ", listwise = ", isTRUE(sp$listwise), ")")),
    catcat = {
      est <- c(col = "pct_col", row = "pct_row", total = "pct_tot")[[pct]]
      list(c("tabla_cruzada", "chisq_w"),
           c(paste0("tabla <- tabla_cruzada(a, b, peso, pct = ", q(pct), ", frecuencias = ", frec, ", ", marcas(est),
                    ",\n  nombre = ", q(p$v1), ")"),
             paste0("prueba <- chisq_w(a, b", if (pond) ", peso", ")   # χ², gl, p y V de Cramér")),
           "prueba[c(\"statistic\", \"df\", \"p\", \"v\")]")
    },
    numcat = list("tabla_grupos", c(paste0("tabla <- tabla_grupos(x, g, peso, ", marcas("pct_col"), ", nombre = ", q(p$v2), ")"),
                                    "prueba <- anova(lm(x ~ g, weights = peso))"), "prueba"),
    numnum = list("tabla_correlacion", "tabla <- tabla_correlacion(x, y)"),
    mrcat = list("tabla_conjunto_grupos", paste0("tabla <- tabla_conjunto_grupos(m, g, peso, frecuencias = ", frec, ", ",
                                                 marcas("pct_col"), ",\n  ref = ref, nombre = ", q(p$v1), ")")),
    mrnum = list(c("tabla_conjunto_numerica", "cruces_resumen_num"),
                 paste0("tabla <- tabla_conjunto_numerica(m, x, peso, ", marcas("pct_col"), ", total = total, nombre = ", q(p$v1), ")")),
    mrmr = list("tabla_dos_conjuntos", paste0("tabla <- tabla_dos_conjuntos(a, b, peso, frecuencias = ", frec, ", ",
                                              marcas("pct_row"), ",\n  nombre = ", q(p$v1), ")")),
    amplia = {
      est <- sp$estadistico %||% c(col = "pct_col", row = "pct_row", total = "pct_tot")[[pct]]
      cubo <- p$cubo
      cols <- if (is.null(sp$cols)) names(cubo$columnas) else intersect(names(cubo$columnas), sp$cols)
      pestana <- if (!is.null(sp$pestana) && !is.null(cubo$control)) {
        if (identical(sp$pestana, cruces_todos)) "Todos" else sp$pestana
      }
      list("tabla_amplia", paste0("tabla <- tabla_amplia(filas, columnas, peso,\n  ponderado = ",
        !isFALSE(sp$ponderado) && cubo$ponderado, ", estadistico = ", q(est), ", ", marcas(est),
        ",\n  mostrar = ", r_texto(as.character(sp$mostrar %||% c("chi", "sig", "v"))),
        ", visibles = ", r_texto(p$etq_columnas[cols]),
        if (!is.null(cubo$control)) paste0(",\n  control = control, todos = ", q(sp$todos %||% "no"),
          if (!is.null(pestana)) paste0(", pestana = ", q(pestana)), ", medio = ", isTRUE(sp$medio)), ")"))
    })
  paste(c(r_cabecera("Tabla", sp), "",
          if (length(llamada[[1]])) r_funciones(c(llamada[[1]], if (p$tipo == "mrnum") "marcas_medias")),
          p$datos, "", llamada[[2]], "tabla", if (length(llamada) > 2) llamada[[3]]), collapse = "\n")
}

# Gráficos: código de ggplot2 ------------------------------------------------------------------------

# Sustituye @NOMBRE@ en una plantilla de código
r_tpl <- function(texto, ...) {
  x <- list(...)
  for (n in names(x)) texto <- gsub(paste0("@", n, "@"), x[[n]], texto, fixed = TRUE)
  texto
}

# Lo que comparten todos los gráficos: porcentajes, textos largos en varias líneas y el tema
r_estilo <- function() {
  dec <- if (identical(idioma(), "en")) "." else ","
  c("library(ggplot2)",
    paste0("porc <- function(z, d = 0) paste0(formatC(100 * z, format = \"f\", digits = d, decimal.mark = \"", dec, "\"), \"%\")"),
    paste0("num <- function(z, d = 1) formatC(z, format = \"f\", digits = d, decimal.mark = \"", dec, "\")"),
    "partir <- function(z, n) vapply(z, function(s) paste(strwrap(s, n), collapse = \"\\n\"), \"\")   # textos largos",
    "tema <- theme_minimal(base_size = 13) +",
    "  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),",
    "        legend.position = \"top\", legend.title = element_blank())")
}

# Intervalo de Wilson del 95%; `n` es la base (con pesos, el tamaño efectivo: (suma de w)^2 / suma de w^2)
r_intervalo <- c(
  "intervalo <- function(p, n, z = qnorm(0.975)) {   # intervalo de Wilson del 95%",
  "  centro <- (p + z^2 / (2 * n)) / (1 + z^2 / n)",
  "  medio <- z * sqrt(pmax(p * (1 - p), 0) / n + z^2 / (4 * n^2)) / (1 + z^2 / n)",
  "  data.frame(lo = pmax(0, centro - medio), hi = pmin(1, centro + medio))",
  "}")

# Los datos del gráfico (`pd`) a partir de las variables preparadas
r_datos_grafico <- function(tipo, pct = "col", ic = FALSE) {
  con_ic <- function(base) if (ic) c("# base de cada porcentaje, para su intervalo", base, "pd <- cbind(pd, intervalo(pd$pct, as.vector(n_ef)))")
  switch(tipo,
    cat = c("n <- xtabs(peso ~ x)", "pd <- data.frame(cat = factor(names(n), levels = names(n)), pct = as.vector(n / sum(n)))",
            con_ic("n_ef <- sum(peso[!is.na(x)])^2 / sum(peso[!is.na(x)]^2)")),
    mr = c("ok <- rowSums(!is.na(m)) > 0", "E <- !is.na(m[ok, , drop = FALSE])   # quién cuenta en la base de cada opción",
           "n <- colSums(m[ok, , drop = FALSE] * peso[ok], na.rm = TRUE)",
           "pd <- data.frame(cat = factor(colnames(m), levels = colnames(m)), pct = as.vector(n / colSums(E * peso[ok])))",
           con_ic("n_ef <- colSums(E * peso[ok])^2 / colSums(E * peso[ok]^2)")),
    catcat = c("ct <- xtabs(peso ~ a + b)",
               paste0("prop <- ", switch(pct, col = "sweep(ct, 2, colSums(ct), \"/\")   # % verticales",
                                         row = "sweep(ct, 1, rowSums(ct), \"/\")   # % horizontales", "ct / sum(ct)   # % sobre el total")),
               "pd <- as.data.frame(as.table(prop))", "names(pd) <- c(\"a\", \"b\", \"pct\")",
               if (pct == "row") "pd$grupo <- pd$a; pd$serie <- pd$b" else "pd$grupo <- pd$b; pd$serie <- pd$a",
               con_ic(c("base <- function(m) switch(\"@PCT@\", col = matrix(colSums(m), nrow(m), ncol(m), byrow = TRUE),",
                        "                           row = matrix(rowSums(m), nrow(m), ncol(m)), matrix(sum(m), nrow(m), ncol(m)))",
                        "n_ef <- base(ct)^2 / base(xtabs(peso^2 ~ a + b))"))),
    mrcat = c("X <- replace(m, is.na(m), 0); E <- 1 * !is.na(m)",
              "por_grupo <- function(M, w) matrix(sapply(levels(g), function(l) colSums(M[g == l, , drop = FALSE] * w[g == l])),",
              "                                   ncol(M), dimnames = list(colnames(M), levels(g)))",
              "pd <- as.data.frame(as.table(por_grupo(X, peso) / por_grupo(E, peso)))", "names(pd) <- c(\"serie\", \"grupo\", \"pct\")",
              con_ic("n_ef <- por_grupo(E, peso)^2 / por_grupo(E, peso^2)")),
    mrmr = c("A <- replace(a, is.na(a), 0); B <- replace(b, is.na(b), 0); EB <- 1 * !is.na(b)",
             "pct <- (t(A * peso) %*% B) / (t(A * peso) %*% EB)",
             "pct[!is.finite(pct)] <- 0", "dimnames(pct) <- list(colnames(a), colnames(b))",
             "pd <- as.data.frame(as.table(pct))", "names(pd) <- c(\"serie\", \"grupo\", \"pct\")",
             con_ic("n_ef <- (t(A * peso) %*% EB)^2 / (t(A * peso^2) %*% EB)")),
    num = "pd <- data.frame(x = x, w = peso)[!is.na(x), ]",
    numcat = "pd <- data.frame(g = g, x = x, w = peso)",
    mrnum = c("pd <- do.call(rbind, lapply(seq_len(ncol(m)), function(j) {   # cada caso, en todas las opciones que marca",
              "  si <- which(m[, j] == 1)", "  if (length(si)) data.frame(g = colnames(m)[j], x = x[si], w = peso[si])", "}))",
              "pd$g <- factor(pd$g, levels = intersect(colnames(m), pd$g))"),
    numnum = "pd <- data.frame(x = x, y = y)")
}

# Las barras, puntos, mapas... de cada tipo de gráfico. `o`: colores, rótulos y si lleva intervalos.
r_dibujo <- function(familia, chart, o) {
  ic <- o$ic
  nota <- if (ic) " +\n  labs(caption = \"@NOTA@\")" else ""
  if (familia == "uno") {
    eje <- "@EJE@"
    v <- switch(chart,
      barras_v = paste0("p <- ggplot(pd, aes(cat, pct)) +\n  geom_col(fill = \"@MAIN@\", width = 0.7) +\n",
        if (ic) "  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.2) +\n",
        "  geom_text(aes(y = ", if (ic) "hi" else "pct", ", label = porc(pct, 1)), vjust = -0.4, size = 3.6) +\n",
        "  scale_y_continuous(labels = porc, expand = expansion(c(0, 0.12))) +\n",
        "  scale_x_discrete(labels = function(z) partir(z, 14)) +\n",
        "  labs(x = NULL, y = @EJE@) + tema + theme(panel.grid.major.y = element_line(colour = \"#E3E3E3\"))"),
      sectores = , anillo = paste0(
        "p <- ggplot(pd, aes(", if (chart == "anillo") "2" else "1", ", pct, fill = cat)) +\n  geom_col(width = 1, colour = \"white\") +\n",
        "  geom_text(aes(label = ifelse(pct >= 0.04, porc(pct), \"\")), position = position_stack(vjust = 0.5),\n",
        "            colour = \"white\", fontface = \"bold\") +\n  coord_polar(theta = \"y\", direction = -1) +\n",
        if (chart == "anillo") "  xlim(c(0.4, 2.5)) +\n",
        "  scale_fill_manual(values = colores, labels = function(z) partir(z, 24)) +\n",
        "  theme_void(base_size = 13) + theme(legend.title = element_blank())"),
      puntos = paste0("p <- ggplot(pd, aes(pct, factor(cat, levels = rev(levels(cat))))) +\n",
        "  geom_segment(aes(x = 0, xend = pct, yend = factor(cat, levels = rev(levels(cat)))), colour = \"@LIGHT@\", linewidth = 1.6) +\n",
        if (ic) "  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.3, orientation = \"y\") +\n",
        "  geom_point(colour = \"@MAIN@\", size = ", if (ic) "3.5" else "5", ") +\n",
        "  geom_text(aes(x = ", if (ic) "hi" else "pct", ", label = porc(pct, 1)), hjust = -0.4, size = 3.6) +\n",
        "  scale_x_continuous(labels = porc, expand = expansion(c(0, 0.15)), limits = c(0, NA)) +\n",
        "  scale_y_discrete(labels = function(z) partir(z, 28)) +\n",
        "  labs(x = @EJE@, y = NULL) + tema +\n",
        "  theme(panel.grid.major.x = element_line(colour = \"#E3E3E3\"), panel.grid.major.y = element_blank())"),
      paste0("p <- ggplot(pd, aes(pct, factor(cat, levels = rev(levels(cat))))) +\n  geom_col(fill = \"@MAIN@\", width = 0.7) +\n",
        if (ic) "  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.2, orientation = \"y\") +\n",
        "  geom_text(aes(x = ", if (ic) "hi" else "pct", ", label = porc(pct, 1)), hjust = -0.1, size = 3.6) +\n",
        "  scale_x_continuous(labels = porc, expand = expansion(c(0, 0.15))) +\n",
        "  scale_y_discrete(labels = function(z) partir(z, 28)) +\n",
        "  labs(x = @EJE@, y = NULL) + tema +\n",
        "  theme(panel.grid.major.x = element_line(colour = \"#E3E3E3\"), panel.grid.major.y = element_blank())"))
    return(paste0(v, nota))
  }
  if (familia == "cruce") {
    return(switch(chart,
      calor = paste0("p <- ggplot(pd, aes(grupo, factor(serie, levels = rev(levels(factor(serie)))), fill = pct)) +\n",
        "  geom_tile(colour = \"white\", linewidth = 1) +\n",
        "  geom_text(aes(label = porc(pct), colour = pct > max(pd$pct) * 0.55), show.legend = FALSE) +\n",
        "  scale_colour_manual(values = c(`TRUE` = \"white\", `FALSE` = \"#1A1A1A\")) +\n",
        "  scale_fill_gradient(low = \"@LOW@\", high = \"@DARK@\", labels = porc, name = @YLAB@) +\n",
        "  scale_x_discrete(labels = function(z) partir(z, 14)) +\n  scale_y_discrete(labels = function(z) partir(z, 22)) +\n",
        "  labs(x = @XL@, y = @FL@) + tema +\n  theme(panel.grid = element_blank(), legend.position = \"right\", legend.title = element_text(size = 10))"),
      burbujas = paste0("p <- ggplot(pd, aes(grupo, factor(serie, levels = rev(levels(factor(serie)))), size = pct, colour = serie)) +\n",
        "  geom_point(alpha = 0.85) +\n  geom_text(aes(label = porc(pct)), size = 3.2, colour = \"#1A1A1A\", vjust = -1.6) +\n",
        "  scale_size_area(max_size = 18, guide = \"none\") +\n  scale_colour_manual(values = colores, guide = \"none\") +\n",
        "  scale_x_discrete(labels = function(z) partir(z, 14)) +\n",
        "  scale_y_discrete(labels = function(z) partir(z, 22), expand = expansion(add = 0.8)) +\n",
        "  labs(x = @XL@, y = @FL@) + tema + theme(panel.grid.major = element_line(colour = \"#F0F0F0\"))"),
      mosaico = paste0("# Ancho de cada columna: el peso de su grupo; alto de cada bloque: el % dentro del grupo\n",
        "m <- ", if (o$pct == "row") "ct" else "t(ct)", "\n",
        "total <- rowSums(m); x1 <- cumsum(total) / sum(total); x0 <- c(0, head(x1, -1))\n",
        "rects <- do.call(rbind, lapply(seq_len(nrow(m)), function(i) {\n",
        "  p <- unname(m[i, ] / total[i])\n",
        "  data.frame(serie = factor(colnames(m), levels = colnames(m)), x0 = x0[i], x1 = x1[i],\n",
        "             y0 = c(0, head(cumsum(p), -1)), y1 = cumsum(p), p = p, row.names = NULL)\n}))\n",
        "p <- ggplot(rects) +\n  geom_rect(aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1, fill = serie), colour = \"white\", linewidth = 1) +\n",
        "  geom_text(aes((x0 + x1) / 2, (y0 + y1) / 2, label = ifelse(p >= 0.06 & x1 - x0 >= 0.06, porc(p), \"\")),\n",
        "            colour = \"white\", fontface = \"bold\") +\n  scale_fill_manual(values = colores) +\n",
        "  scale_x_continuous(breaks = (x0 + x1) / 2, labels = partir(rownames(m), 14), expand = c(0, 0)) +\n",
        "  scale_y_continuous(labels = porc, expand = c(0, 0)) +\n",
        "  labs(x = @XMOS@, y = @YMOS@, fill = @FL@) + tema + theme(panel.grid = element_blank(), legend.position = \"bottom\")"),
      {
        apil <- chart == "apiladas"
        pos <- if (apil) "\"stack\"" else "position_dodge(width = 0.8)"
        paste0("p <- ggplot(pd, aes(grupo, pct, fill = serie, group = serie)) +\n",
          "  geom_col(position = ", pos, ", width = ", if (apil) "0.7" else "0.75", ") +\n",
          if (ic) "  geom_errorbar(aes(ymin = lo, ymax = hi), position = position_dodge(width = 0.8), width = 0.25) +\n",
          if (apil || o$pocas) paste0("  geom_text(aes(", if (ic) "y = hi, ", "label = ifelse(pct >= 0.04, porc(pct), \"\")),\n            position = ",
            if (apil) "position_stack(vjust = 0.5), colour = \"white\"" else "position_dodge(width = 0.8), vjust = -0.4", ", size = 3.3) +\n"),
          "  scale_fill_manual(values = colores, labels = function(z) partir(z, 34)) +\n",
          "  scale_y_continuous(labels = porc, expand = expansion(c(0, ", if (ic) "0.11" else "0.05", "))) +\n",
          "  scale_x_discrete(labels = function(z) partir(z, 14)) +\n",
          "  labs(x = @XL@, y = @YLAB@) + tema +\n",
          "  theme(panel.grid.major.y = element_line(colour = \"#E3E3E3\"), legend.position = \"bottom\")",
          if (o$larga) " +\n  guides(fill = guide_legend(ncol = 2, byrow = TRUE))", nota)
      }))
  }
  if (familia == "numerica") {
    media <- paste0("  geom_vline(xintercept = media, colour = \"@DARK@\", linetype = \"dashed\") +\n",
                    "  annotate(\"text\", x = media, y = Inf, label = paste(\"@MEDIA@\", num(media)), hjust = -0.05, vjust = 1.5,\n",
                    "           colour = \"@DARK@\", size = 3.6)")
    antes <- "media <- sum(pd$w * pd$x) / sum(pd$w)\nbins <- min(30, max(10, ceiling(log2(nrow(pd)) + 1) * 2))\n"
    fin_y <- " + tema + theme(panel.grid.major.y = element_line(colour = \"#E3E3E3\"))"
    fin_x <- " + tema + theme(panel.grid.major.x = element_line(colour = \"#E3E3E3\"))"
    return(switch(chart,
      hist_dens = paste0(antes, "p <- ggplot(pd, aes(x, weight = w)) +\n",
        "  geom_histogram(aes(y = after_stat(density)), bins = bins, fill = \"@LIGHT@\", colour = \"white\") +\n",
        "  geom_density(colour = \"@MAIN@\", linewidth = 1.1) +\n", media, " +\n  labs(x = @XL@, y = \"@DENS@\")", fin_y),
      densidad = paste0(antes, "p <- ggplot(pd, aes(x, weight = w)) +\n",
        "  geom_density(fill = \"@MAIN@\", alpha = 0.35, colour = \"@MAIN@\", linewidth = 1) +\n", media,
        " +\n  labs(x = @XL@, y = \"@DENS@\")", fin_y),
      caja = paste0("p <- ggplot(pd, aes(x, \"\", weight = w)) +\n",
        "  geom_boxplot(fill = \"@LIGHT@\", colour = \"@DARK@\", width = 0.4) +\n",
        "  stat_summary(aes(group = 1), fun = mean, geom = \"point\", shape = 23, size = 3.5, fill = \"white\", orientation = \"y\") +\n",
        "  labs(x = @XL@, y = NULL, caption = \"@ROMBO@\")", fin_x),
      violin = paste0("p <- ggplot(pd, aes(x, \"\")) +\n  geom_violin(fill = \"@LIGHT@\", colour = \"@DARK@\", orientation = \"y\") +\n",
        "  geom_boxplot(width = 0.12, fill = \"white\", outlier.shape = NA) +\n  labs(x = @XL@, y = NULL)", fin_x),
      paste0(antes, "p <- ggplot(pd, aes(x, weight = w)) +\n  geom_histogram(bins = bins, fill = \"@MAIN@\", colour = \"white\") +\n",
        media, " +\n  labs(x = @XL@, y = \"@CASOS@\")", fin_y)))
  }
  if (familia == "grupos") {
    ejes <- paste0("  scale_fill_manual(values = colores) + scale_colour_manual(values = colores) +\n",
                   "  scale_x_discrete(labels = function(z) partir(z, 14)) +\n  labs(x = @XL@, y = @YL@) +\n",
                   "  tema + theme(panel.grid.major.y = element_line(colour = \"#E3E3E3\"))")
    rombo <- "  stat_summary(fun = mean, geom = \"point\", shape = 23, size = 3, fill = \"white\") +\n"
    return(switch(chart,
      violin = paste0("p <- ggplot(pd, aes(g, x, fill = g)) +\n  geom_violin(alpha = 0.8, show.legend = FALSE, colour = NA) +\n",
        "  geom_boxplot(width = 0.12, fill = \"white\", outlier.shape = NA) +\n", rombo, ejes),
      medias = paste0("s <- do.call(rbind, lapply(levels(pd$g), function(l) {   # media de cada grupo y su intervalo del 95%\n",
        "  x <- pd$x[pd$g == l]; w <- pd$w[pd$g == l]\n  m <- sum(w * x) / sum(w)\n",
        "  se <- sqrt(sum(w * (x - m)^2) / (sum(w) - sum(w^2) / sum(w))) / sqrt(length(x))\n",
        "  data.frame(g = factor(l, levels = levels(pd$g)), m = m, lo = m - 1.96 * se, hi = m + 1.96 * se)\n}))\n",
        "p <- ggplot(s, aes(g, m, colour = g)) +\n  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.2, linewidth = 1, show.legend = FALSE) +\n",
        "  geom_point(size = 4, show.legend = FALSE) +\n  geom_text(aes(label = num(m)), hjust = -0.5, size = 3.6, colour = \"#333333\") +\n",
        ejes, " +\n  labs(y = @YMEDIA@, caption = \"@IC95@\")"),
      densidades = paste0("p <- ggplot(pd, aes(x, weight = w, fill = g, colour = g)) +\n  geom_density(alpha = 0.25, linewidth = 1) +\n",
        "  scale_fill_manual(values = colores) + scale_colour_manual(values = colores) +\n",
        "  labs(x = @YL@, y = \"@DENS@\", fill = @XL@, colour = @XL@) +\n",
        "  tema + theme(panel.grid.major.y = element_line(colour = \"#E3E3E3\"), legend.position = \"bottom\")"),
      puntos = paste0("p <- ggplot(pd, aes(g, x, colour = g)) +\n",
        "  geom_jitter(width = 0.25, height = 0, alpha = 0.45, size = 1.6, show.legend = FALSE) +\n",
        "  stat_summary(fun = mean, geom = \"crossbar\", width = 0.5, colour = \"black\", linewidth = 0.4) +\n",
        ejes, " +\n  labs(caption = \"@BARRA@\")"),
      paste0("p <- ggplot(pd, aes(g, x, fill = g)) +\n  geom_boxplot(width = 0.55, alpha = 0.85, show.legend = FALSE) +\n",
             rombo, ejes, " +\n  labs(caption = \"@ROMBO@\")")))
  }
  # dos numéricas
  base <- "p <- ggplot(pd, aes(x, y)) +\n  geom_point(colour = \"@MAIN@\", alpha = 0.4, size = 1.8) +\n"
  fin <- "  labs(x = @XL@, y = @YL@) + tema + theme(panel.grid.major = element_line(colour = \"#E3E3E3\"))"
  switch(chart,
    curva = paste0(base, "  geom_smooth(method = \"loess\", formula = y ~ x, colour = \"@SEGUNDO@\", fill = \"@LIGHT@\") +\n", fin),
    densidad2d = paste0("p <- ggplot(pd, aes(x, y)) +\n  geom_bin2d(bins = 30) +\n  scale_fill_gradient(low = \"@LOW@\", high = \"@DARK@\", name = \"@CASOS@\") +\n",
                        fin, " + theme(legend.position = \"right\")"),
    tramos = paste0("# Media de y en cada décimo de x, con su intervalo del 95%\n",
      "tramo <- cut(pd$x, unique(quantile(pd$x, seq(0, 1, 0.1))), include.lowest = TRUE)\n",
      "s <- do.call(rbind, lapply(split(pd, tramo), function(z) if (nrow(z)) {\n  se <- sd(z$y) / sqrt(nrow(z))\n",
      "  data.frame(x = median(z$x), m = mean(z$y), lo = mean(z$y) - 1.96 * se, hi = mean(z$y) + 1.96 * se)\n}))\n",
      "p <- ggplot(s, aes(x, m)) +\n  geom_line(colour = \"@DARK@\", linewidth = 1) +\n",
      "  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0, colour = \"@MAIN@\") +\n  geom_point(colour = \"@MAIN@\", size = 3.5) +\n",
      fin, " +\n  labs(y = @YMEDIA@, caption = \"@DECIMOS@\")"),
    paste0(base, "  geom_smooth(method = \"lm\", formula = y ~ x, colour = \"@DARK@\", fill = \"@LIGHT@\") +\n", fin))
}

# Script de ggplot2 del gráfico que se ve. NULL si el resultado no tiene gráfico.
codigo_grafico <- function(d, sp) {
  if (!is.null(sp$nombres)) {
    old <- options(caring.nombres = sp$nombres)
    on.exit(options(old))
  }
  r <- explore_from_spec(d, sp)
  if (is.null(r$plot)) return(NULL)
  tres <- identical(sp$mode, "three")
  if (tres) {
    l <- cruces_lados(d, sp$filas %||% sp$v1, sp$columnas %||% sp$v2)
    uno <- sp
    uno$mode <- "two"; uno$v1 <- l$filas; uno$v2 <- l$columnas; uno$filas <- uno$columnas <- NULL
  } else uno <- sp
  p <- r_preparar(d, uno)
  tipo <- p$tipo
  p$datos <- p$datos[!startsWith(p$datos, "total <- ")]           # solo lo usa la tabla
  pct <- if (tres) {
    c(pct_col = "col", pct_row = "row", pct_tot = "total", n = "col")[[sp$estadistico %||% c(col = "pct_col", row = "pct_row", total = "pct_tot")[[sp$pct %||% "col"]]]]
  } else sp$pct %||% "col"
  if (tipo == "mrcat") pct <- "col"
  if (tipo == "mrmr") pct <- "row"
  familia <- switch(tipo, cat = , mr = "uno", catcat = , mrcat = , mrmr = "cruce", num = "numerica", numcat = , mrnum = "grupos", "xy")
  clase <- if (tres) paste0(tipo, "3") else switch(tipo, mr = "mr", tipo)
  chart <- r$chart %||% pick_chart(sp$chart, clase)
  ic <- isTRUE(r$ic)

  # colores: los de la paleta activa, cada categoría el suyo aunque cambie de sitio
  vistos <- r$pd %||% r$plot$data                             # no todos los tipos los guardan aparte
  serie <- vistos$serie %||% vistos$g %||% vistos$cat
  colores <- if (is.factor(serie)) pal_serie(serie)
  v1 <- p$v1; v2 <- p$v2
  if (familia == "cruce") {
    xl <- if (tipo == "mrcat") v2 else if (tipo == "mrmr") v2 else if (pct == "row") v1 else v2
    fl <- if (tipo == "mrcat") v1 else if (tipo == "mrmr") v1 else if (pct == "row") v2 else v1
    ylab <- if (tipo == "mrcat") paste(t_("% de casos dentro de"), tolower(v2))
            else if (tipo == "mrmr") paste(t_("% de quienes marcan cada opción de"), tolower(v1))
            else if (pct == "total") t_("% del total") else paste(t_("% dentro de"), tolower(xl))
  } else {
    xl <- if (familia == "grupos") (if (tipo == "mrnum") v1 else v2) else v1
    fl <- NULL; ylab <- NULL
  }
  yl <- if (familia == "grupos") (if (tipo == "mrnum") v2 else v1) else v2
  o <- list(ic = ic, pct = pct, pocas = length(colores) <= 4, larga = is.factor(serie) && sum(nchar(levels(serie))) > 60)
  dibujo <- r_dibujo(familia, chart, o)

  if (tres) {                                                # un panel por cada categoría de la variable de control
    control <- cruces_cubo_de_spec(d, sp)$control
    nivel <- levels(droplevels(d[[sp$v3]]))
    ctrl <- control$niveles
    lineas <- p$datos
    # los niveles de las dos variables, con todos los casos; las filas de cada panel se eligen después
    lineas <- lineas[!grepl("^(ok <- |a <- a\\[|x <- x\\[)", lineas)]
    cuales <- if (tipo == "catcat") c("a", "b") else c("x", "g")
    datos <- c(lineas, paste0("control <- ", r_factor(sp$v3, ctrl)),
               "todo <- list(", paste0("  ", paste(c(cuales, "peso"), c(cuales, "peso"), sep = " = ", collapse = ", ")), ")",
               "panel <- function(capa) {",
               paste0("  s <- !is.na(control) & control == capa & !is.na(todo$", cuales[1], ") & !is.na(todo$", cuales[2], ")"),
               paste0("  ", paste0(c(cuales, "peso"), " <- todo$", c(cuales, "peso"), "[s]", collapse = "; ")),
               if (tipo == "catcat") "  a <- droplevels(a); b <- droplevels(b)" else "  g <- droplevels(g)",
               paste0("  ", gsub("@PCT@", pct, r_datos_grafico(tipo, pct, ic))),
               "  pd$capa <- capa", "  pd", "}",
               "pd <- do.call(rbind, lapply(levels(control), panel))",
               "pd$capa <- factor(pd$capa, levels = levels(control))")
    dibujo <- paste0(dibujo, " +\n  facet_wrap(vars(capa), ncol = ", if (length(ctrl) == 4) 2 else min(3, length(ctrl)), ")")
  } else datos <- c(p$datos, "", gsub("@PCT@", pct, r_datos_grafico(tipo, pct, ic)))

  P <- active_palette()
  texto <- function(x) r_texto(x %||% "")
  nota <- if (ic) t_("Líneas: intervalo de confianza del 95%") else ""
  dibujo <- r_tpl(dibujo, MAIN = P$main, LIGHT = P$light, DARK = P$dark, LOW = P$low, SEGUNDO = P$colors[2],
    EJE = texto(if (tipo == "mr") t_("% de casos") else t_("% de respuestas válidas")),
    XL = texto(xl), YL = texto(yl), FL = texto(fl), YLAB = texto(ylab),
    XMOS = texto(paste(xl, t_("(ancho = peso de cada grupo)"))), YMOS = texto(paste(t_("% dentro de"), tolower(xl %||% ""))),
    YMEDIA = texto(paste(t_("Media de"), tolower(yl %||% ""))), NOTA = nota, DENS = t_("Densidad"), CASOS = t_("Casos"),
    MEDIA = t_("media"), ROMBO = t_("El rombo es la media"), BARRA = t_("La barra negra es la media"), IC95 = t_("Barras: intervalo de confianza del 95%"),
    DECIMOS = t_("Puntos: media en cada décimo de la variable horizontal (IC 95%)"))
  if (tipo == "mrnum") dibujo <- paste0(dibujo, " +\n  labs(caption = ", r_texto(paste(c(
    switch(chart, medias = t_("Barras: intervalo de confianza del 95%"), puntos = t_("La barra negra es la media"),
           violin = , densidades = NULL, t_("El rombo es la media")),
    t_("Cada caso cuenta en todas las opciones que marca")), collapse = " · ")), ")")
  if (tres) dibujo <- paste0(dibujo, " +\n  theme(strip.text = element_text(face = \"bold\", size = 11, hjust = 0),\n",
                             "        strip.background = element_rect(fill = \"#EEF4FE\", colour = NA))")
  paste(c(r_cabecera("Gráfico", sp), "", r_estilo(), if (ic) r_intervalo,
          if (!is.null(colores)) paste0("colores <- ", r_texto(colores)), "",
          datos, "", dibujo, "p"), collapse = "\n")
}

# Incidencias: la red, con netCoin::allNet ------------------------------------------------------------

codigo_incidencias <- function(d, s) {
  inc <- mr_network_incidences(d, s)                   # para los nombres de las opciones, tal como salen en la red
  w <- s$weight %||% ""
  peso <- if (nzchar(w)) d[[w]] else rep(1, nrow(d))
  ok <- stats::complete.cases(inc$m) & !is.na(peso)
  keep <- colSums(inc$m[ok, , drop = FALSE]) > 0
  sets <- mrsets(d)
  lineas <- character(); partes <- character(); hasta <- 0L
  siguientes <- function(n) {                          # las próximas n columnas de la tabla
    i <- hasta + seq_len(n)
    hasta <<- hasta + n
    names(inc$m)[i]
  }
  for (id in unlist(s$vars)) {
    m <- paste0("m", length(partes) + 1L)
    partes <- c(partes, m)
    if (startsWith(id, "mr:")) {
      set <- sets[[sub("^mr:", "", id)]]
      sola <- set
      sola[c("ninguno", "fila_nsnc", "base")] <- NULL   # en la red solo van las opciones
      opciones <- names(mr_incidences(d, sola))
      lineas <- c(lineas, paste0(m, " <- ", r_conjunto(set$name, opciones)))
      if (identical(set$base, "opcion")) {
        np <- as.character(unlist(set$np))
        np <- if (length(np)) mr_equivalentes(d, set$vars, np) else character()
        lineas <- c(lineas,
          "# en la red, quien no contesta una opción cuenta como que no la marca; fuera solo quien no tiene ningún dato",
          paste0("respuestas <- sapply(datos[", r_texto(set$vars), "], as.character)"),
          paste0(m, "[is.na(", m, ")] <- 0"),
          paste0(m, "[rowSums(!(is.na(respuestas)", if (length(np)) paste0(" | array(respuestas %in% ", r_texto(np), ", dim(respuestas))"),
                 ")) == 0, ] <- NA"))
      }
      lineas <- c(lineas, paste0("colnames(", m, ") <- ", r_texto(siguientes(length(opciones)))))
    } else {                                            # una variable de texto: se parte por el separador
      x <- as.character(d[[id]])
      opciones <- sort(unique(trimws(unlist(strsplit(x[!is.na(x)], s$sep %||% ";", fixed = TRUE)))))
      opciones <- opciones[nzchar(opciones)]
      lineas <- c(lineas,
        paste0("texto <- as.character(", col(id), ")"),
        paste0("partes <- lapply(strsplit(ifelse(is.na(texto), \"\", texto), ", r_texto(s$sep %||% ";"), ", fixed = TRUE), trimws)"),
        "opciones <- sort(unique(unlist(partes)))", "opciones <- opciones[nzchar(opciones)]",
        paste0(m, " <- matrix(as.integer(unlist(lapply(partes, function(p) opciones %in% p))), ncol = length(opciones), byrow = TRUE)"),
        paste0(m, "[is.na(texto), ] <- NA"),
        paste0("colnames(", m, ") <- ", r_texto(siguientes(length(opciones)))))
    }
  }
  for (v in unlist(s$cross)) {
    niveles <- levels(droplevels(d[[v]]))
    m <- paste0("m", length(partes) + 1L)
    partes <- c(partes, m)
    lineas <- c(lineas, paste0("f <- ", r_factor(v, niveles), "   # cada categoría, un nodo más"),
                paste0(m, " <- sapply(levels(f), function(l) as.integer(f == l))"),
                paste0("colnames(", m, ") <- ", r_texto(siguientes(length(niveles)))))
  }

  nodos <- data.frame(nombre = names(inc$m)[keep], grupo = inc$grupo[keep])
  tabla_nodos <- paste0("nodos <- data.frame(nombre = ", r_texto(nodos$nombre), ",\n  grupo = ", r_texto(nodos$grupo))
  if (!is.null(s$labels)) {
    mr <- data.frame(nombre = nodos$nombre, grupo = nodos$grupo, grupo_id = inc$grupo_id[keep],
                     opcion = inc$opcion[keep], opcion_id = inc$opcion_id[keep], stringsAsFactors = FALSE)
    tabla_nodos <- paste0(tabla_nodos, ",\n  etiqueta = ", r_texto(mr_etiquetas(mr, s$labels)))
  }

  opciones <- compact(list(
    procedures = net_procedures(s), criteria = "Z", maxL = net_pmax(s), frequency = TRUE,
    Bonferroni = isTRUE(s$bonferroni), minimum = if (isTRUE(s$min_freq > 0)) s$min_freq,
    language = idioma(), main = nz(s$title), note = nz(s$note), community = nz(s$community),
    layout = net_layout(s$layout), degreeFilter = if (isTRUE(s$degree > 0)) s$degree,
    cex = if (!is.null(s$cex) && s$cex != 1) s$cex))
  valor <- function(x) paste(deparse(x, width.cutoff = 100), collapse = "\n    ")
  llamada <- paste0("red <- allNet(incidences = m, ", if (nzchar(w)) "weight = peso, ",
                    "nodes = nodos, name = \"nombre\", color = \"grupo\",\n  ",
                    paste(names(opciones), vapply(opciones, valor, ""), sep = " = ", collapse = ",\n  "), ")")

  paste(c("# Red de incidencias generada con caring2 (netCoin::allNet)",
          "# Ejecuta antes el script de preparación de datos, que deja `datos` y `conjuntos`.",
          "library(netCoin)", "",
          "# Tabla de incidencias: una fila por caso y una columna por opción (1 = la marca)",
          lineas,
          paste0("m <- cbind(", paste(partes, collapse = ", "), ")"), "",
          paste0(tabla_nodos, ")"),
          if (nzchar(w)) c(paste0("peso <- ", col(w)), "ok <- complete.cases(m) & !is.na(peso)", "peso <- peso[ok]")
          else "ok <- complete.cases(m)",
          "m <- as.data.frame(m[ok, nodos$nombre, drop = FALSE])", "",
          llamada,
          if (!is.null(s$labels)) "red$options$nodeLabel <- \"etiqueta\"",
          "plot(red)  # abre la red en el navegador"), collapse = "\n")
}

# Las demás redes ------------------------------------------------------------------------------------

r_valor <- function(x) paste(deparse(x, width.cutoff = 100), collapse = "\n    ")
r_llamada <- function(fun, args, primero = character()) {
  a <- c(primero, if (length(args)) paste(names(args), vapply(args, r_valor, ""), sep = " = "))
  paste0("red <- ", fun, "(", paste(a, collapse = ",\n  "), ")")
}
# Un vector con nombres, escrito en el script
r_vector <- function(nombre, x) paste0(nombre, " <- ", r_valor(x))

# Lo que comparten surCoin, netCorr, logCoin… (igual que en net_build)
r_comunes <- function(s) compact(list(
  language = idioma(), main = nz(s$title), note = nz(s$note), community = nz(s$community),
  layout = net_layout(s$layout), degreeFilter = if (isTRUE(s$degree > 0)) s$degree,
  cex = if (!is.null(s$cex) && s$cex != 1) s$cex))

# Los nombres legibles de los nodos (net_readable), tal como han quedado en la red que se ve
r_rotulos <- function(d, s, net) {
  nodos <- net$nodes
  if (is.null(nodos) || is.null(nodos$etiqueta)) return(character())
  nom <- net$options$nodeName %||% "nombre"
  ids <- as.character(nodos[[nom]] %||% rownames(nodos))
  out <- c("# Nombres de los nodos como se ven en pantalla",
           r_vector("etiquetas", stats::setNames(as.character(nodos$etiqueta), ids)),
           paste0("red$nodes$etiqueta <- unname(etiquetas[as.character(red$nodes[[", q(nom), "]])])"),
           "red$options$nodeLabel <- \"etiqueta\"")
  col_var <- Filter(function(k) is.character(nodos[[k]]) || is.factor(nodos[[k]]), intersect(c("variable", "var"), names(nodos)))
  if (length(col_var)) {
    k <- col_var[[1]]
    v <- intersect(unique(c(as.character(unlist(s$vars)), as.character(unlist(s$dep)))), names(d))
    out <- c(out, "# la leyenda de colores, con la etiqueta de cada variable",
             r_vector("variables", stats::setNames(vapply(v, function(x) var_label(d, x), ""), v)),
             paste0("de_variable <- as.character(red$nodes[[", q(k), "]])"),
             "con <- de_variable %in% names(variables)",
             "de_variable[con] <- variables[de_variable[con]]",
             paste0("red$nodes[[", q(k), "]] <- de_variable"))
  }
  out
}

# coincidencias, correlaciones y log-lineal: una llamada a netCoin
codigo_red_simple <- function(s) {
  vars <- as.character(unlist(s$vars))
  w <- if (nzchar(s$weight %||% "")) s$weight
  maxL <- net_pmax(s)
  datos <- paste0("datos[", r_texto(c(vars, w)), "]")
  switch(s$type,
    coincidencias = list(fun = "surCoin", primero = paste0("data = ", datos), args = c(compact(list(
      variables = vars, weight = w, procedures = net_procedures(s), criteria = "Z", maxL = maxL, frequency = TRUE,
      Bonferroni = isTRUE(s$bonferroni), minimum = if (isTRUE(s$min_freq > 0)) s$min_freq, color = "variable")), r_comunes(s))),
    correlaciones = list(fun = "netCorr", primero = c(paste0("variables = datos[", r_texto(vars), "]"),
                                                      if (!is.null(w)) paste0("weight = ", col(w))),
      args = c(list(method = cor_metodos_spec(s), pairwise = isTRUE(s$pairwise), frequency = TRUE, criteria = "p",
                    maxL = maxL, Bonferroni = isTRUE(s$bonferroni)), r_comunes(s))),
    loglineal = list(fun = "logCoin", primero = paste0("data = ", datos), args = c(compact(list(
      variables = vars, weight = w, order = s$order %||% 2, pmax = maxL, twotails = isTRUE(s$twotails), color = "var")), r_comunes(s))))
}

# Regresión: se preparan los datos como glm_prepare() y se llama a glmCoin
codigo_regresion <- function(d, s) {
  dep <- unique(s$dep[nzchar(s$dep)])
  vars <- as.character(unlist(s$vars))
  w <- if (nzchar(s$weight %||% "")) s$weight
  prep <- glm_prepare(d, dep, vars, w)
  lineas <- paste0("dd <- datos[", r_texto(unique(c(dep, vars))), "]")
  for (v in dep) {
    y <- d[[v]]
    if (is.numeric(y) || nlevels(factor(y)) != 2) next
    primera <- levels(factor(y))[1]
    nueva <- make.names(paste0(v, "_", primera))
    lineas <- c(lineas, paste0("# «", v, "» tiene dos categorías: se explica la primera"),
                paste0("dd[[", q(nueva), "]] <- as.numeric(factor(", col(v), ") == ", r_texto(primera), ")"),
                if (!v %in% vars) paste0("dd[[", q(v), "]] <- NULL"))
  }
  lineas <- c(lineas, "for (v in names(dd)) if (is.factor(dd[[v]])) dd[[v]] <- factor(dd[[v]], ordered = FALSE)",
              if (is.null(w)) "ok <- complete.cases(dd)" else paste0("ok <- complete.cases(dd) & !is.na(", col(w), ")"))
  args <- c(list(pmax = net_pmax(s), linkBipolar = TRUE, hideNegative = !isFALSE(s$hide_neg),
                 hideIsolated = !isFALSE(s$isolated)), r_comunes(s))
  args$community <- NULL
  list(lineas = lineas, fun = "glmCoin",
       primero = c(paste0("formulas = ", r_texto(prep$formula)), "data = dd[ok, , drop = FALSE]",
                   if (!is.null(w)) paste0("weights = ", col(w), "[ok]")), args = args)
}

# Nube de puntos: surScat con los mismos argumentos que usa la pantalla (scat_args)
codigo_nube <- function(d, s, net = NULL) {
  w <- if (nzchar(s$weight %||% "")) s$weight
  common <- r_comunes(s)
  args <- scat_args(d, s, common)
  columnas <- names(args$data)
  # Las comunidades que han salido en pantalla, con los mismos argumentos (com_args)
  despues <- character()
  hechas <- Filter(function(m) length(columnas_de_metodo(names(net$nodes), m)) > 0, comunidades_pedidas(s))
  if (length(hechas)) {
    com <- com_args(d, s, args)
    despues <- c("# Comunidades de casos: cada una añade una columna de grupos", vapply(hechas, function(m)
      r_llamada("addCommunities", c(com, list(community = m)), c("red", paste0("datos[", r_texto(columnas), "]"))), ""))
  }
  args$data <- NULL
  if (length(s$color) && nzchar(s$color)) {          # «Colorear por»
    despues <- c(despues, if (startsWith(s$color, "g:")) {
      m <- sub("^g:", "", s$color)
      paste0("red$options$nodeColor <- utils::tail(grep(\"^", if (m == "latent") "L[CP]A" else m, "\\\\(\", names(red$nodes), value = TRUE), 1)")
    } else paste0("red$options$nodeColor <- ", r_texto(s$color), "   # color de los puntos"))
  }
  if (length(args$biplot)) {
    largo <- 40                                        # como biplot_rotulado()
    et <- vapply(args$biplot, function(v) var_label(d, v), "")
    et <- ifelse(nchar(et) > largo, paste0(substr(et, 1, largo - 1), "…"), et)
    despues <- c(despues, "# Las flechas del biplot, con la etiqueta de cada variable",
      r_vector("etiquetas", stats::setNames(et, args$biplot)),
      "for (i in seq_along(red$vectors)) {", "  flechas <- red$vectors[[i]]$items",
      if (isTRUE(s$biplot_fit)) "  flechas <- flechas[which(flechas$fit >= 0.05), , drop = FALSE]   # solo las que el plano recoge",
      "  flechas$variable <- unname(etiquetas[as.character(flechas$variable)])", "  red$vectors[[i]]$items <- flechas", "}")
  }
  # con muestra, conglomerados o puntos separados hay azar: la semilla hace que el script dé siempre lo mismo
  list(lineas = "set.seed(1)", fun = "surScat", primero = paste0("data = datos[", r_texto(columnas), "]"),
       args = args, despues = despues)
}

# Evolución temporal: los periodos como los prepara time_periods() y timeCoin
codigo_evolucion <- function(d, s) {
  p <- time_periods(d, s)                              # además comprueba que se puede
  fecha <- inherits(d[[s$start]], c("Date", "POSIXct"))
  tiempo <- function(v) {
    x <- d[[v]]
    if (inherits(x, c("Date", "POSIXct"))) paste0("as.Date(", col(v), ")")
    else if (is.numeric(x)) col(v)
    else paste0("suppressWarnings(as.numeric(as.character(", col(v), ")))")
  }
  grupo <- if (nzchar(s$group %||% "")) s$group
  info <- if (nzchar(s$info %||% "")) s$info
  g_lab <- if (!is.null(grupo)) var_label(d, grupo)
  if (length(g_lab) && g_lab %in% c("Nombre", "Inicio", "Fin")) g_lab <- paste(g_lab, "(grupo)")
  cn <- t_(c("Nombre", "Inicio", "Fin", "Información"))
  columnas <- c(cn[1:3], g_lab, if (!is.null(info)) cn[4])
  lineas <- c(paste0("inicio <- ", tiempo(s$start)), paste0("fin <- ", tiempo(s$end)),
    paste0("nombre <- as.character(", col(s$name), ")"),
    "ok <- !is.na(inicio) & !is.na(nombre) & nzchar(nombre)",
    if (fecha) "fin[is.na(fin)] <- Sys.Date()   # sin fin: sigue hasta hoy"
    else "fin[is.na(fin)] <- max(c(inicio, fin), na.rm = TRUE)   # sin fin: hasta el último año",
    "periodos <- data.frame(nombre = make.unique(nombre[ok], sep = \" \"), inicio = inicio[ok], fin = fin[ok])",
    if (!is.null(grupo)) c(paste0("periodos$grupo <- as.character(", col(grupo), ")[ok]"),
                           paste0("periodos$grupo[is.na(periodos$grupo)] <- ", r_texto(t_("(sin grupo)")))),
    if (!is.null(info)) paste0("periodos$info <- htmltools::htmlEscape(as.character(", col(info), ")[ok])"),
    if (inherits(p[[2]], "character")) c("periodos$inicio <- format(periodos$inicio, \"%Y-%m-%d\")",
                                         "periodos$fin <- format(periodos$fin, \"%Y-%m-%d\")"),
    paste0("names(periodos) <- ", r_texto(columnas)))
  list(lineas = lineas, fun = "timeCoin", primero = "periods = periodos", args = compact(list(
    name = cn[1], start = cn[2], end = cn[3], group = g_lab, info = if (!is.null(info)) cn[4],
    main = nz(s$title), note = nz(s$note), language = idioma(), cex = if (!is.null(s$cex) && s$cex != 1) s$cex)))
}

# Ecuaciones estructurales: lavaan y la red de sus estimaciones (sem_fit y sem_graph)
codigo_sem <- function(d, s, net) {
  ps <- sem_parse(s$model)
  latentes <- unique(vapply(Filter(function(p) p$op == "=~", ps), `[[`, "", "lhs"))
  observadas <- setdiff(unique(unlist(lapply(ps, function(p) c(p$lhs, p$rhs)))), latentes)
  factores <- observadas[vapply(d[observadas], is.factor, logical(1))]
  pedidas <- unlist(lapply(Filter(function(p) p$op == "~~", ps), function(p) paste(p$lhs, p$rhs)))
  w <- if (nzchar(s$weight %||% "")) s$weight
  lineas <- c(paste0("modelo <- ", r_valor(paste(vapply(ps, `[[`, "", "line"), collapse = "\n"))),
    paste0("dd <- datos[", r_texto(observadas), "]"),
    if (length(factores)) c("# las categóricas entran con sus códigos",
      paste0("for (v in ", r_texto(factores), ") dd[[v]] <- as.numeric(as.integer(dd[[v]]))")),
    if (!is.null(w)) c(paste0("dd$.peso <- ", col(w)), "dd <- dd[!is.na(dd$.peso) & dd$.peso > 0, , drop = FALSE]"),
    paste0("ajuste <- sem(modelo, data = dd, missing = \"ml\"",
           if (!is.null(w)) ", sampling.weights = \".peso\", estimator = \"MLR\"", ")"),
    "summary(ajuste, standardized = TRUE, fit.measures = TRUE)", "",
    "# Los enlaces: cargas, regresiones y las correlaciones que pide el modelo",
    "pe <- parameterEstimates(ajuste, standardized = TRUE)",
    paste0("pedidas <- ", if (length(pedidas)) r_texto(pedidas) else "character()"),
    "pe <- pe[pe$op %in% c(\"~\", \"=~\") | (pe$op == \"~~\" & pe$lhs != pe$rhs &",
    "         (paste(pe$lhs, pe$rhs) %in% pedidas | paste(pe$rhs, pe$lhs) %in% pedidas)), ]",
    "links <- data.frame(",
    "  Source = ifelse(pe$op == \"~\", pe$rhs, pe$lhs), Target = ifelse(pe$op == \"~\", pe$lhs, pe$rhs),",
    "  relacion = c(\"~\" = \"Regresión\", \"=~\" = \"Carga factorial\", \"~~\" = \"Correlación\")[pe$op],",
    "  b = round(pe$est, 3), se = round(pe$se, 3), z = round(pe$z, 2), pvalue = round(pe$pvalue, 4),",
    "  beta = round(pe$std.all, 3))",
    "links$`|beta|` <- abs(links$beta)",
    paste0("links$texto <- formatC(links$beta, format = \"f\", digits = 2, decimal.mark = \"",
           if (identical(idioma(), "en")) "." else ",", "\")"),
    if (length(pedidas)) c("# una correlación no tiene dirección: una flecha en cada sentido y el valor en una sola",
      "cor <- links[links$relacion == \"Correlación\", ]",
      "links <- rbind(links, transform(cor, Source = cor$Target, Target = cor$Source, texto = rep(\"\", nrow(cor))))"),
    "latentes <- unique(pe$lhs[pe$op == \"=~\"])",
    "nombres <- unique(c(links$Source, links$Target))",
    "nodes <- data.frame(nombre = nombres, tipo = ifelse(nombres %in% latentes, \"Latente\", \"Observada\"))",
    "r2 <- lavInspect(ajuste, \"r2\")",
    "nodes$R2 <- if (length(r2)) round(unname(r2[nodes$nombre]), 3) else NA")
  disposicion <- net_layout(s$layout)
  args <- compact(list(name = "nombre", color = "tipo", shape = "tipo", lwidth = "|beta|", lcolor = "beta",
    linkBipolar = TRUE, showArrows = TRUE, ltext = "texto", language = idioma(), main = nz(s$title),
    layout = disposicion, cex = if (!is.null(s$cex) && s$cex != 1) s$cex))
  primero <- c("nodes = nodes", "links = links")
  if (is.null(disposicion)) {
    lineas <- c(lineas, "", "# Disposición de izquierda a derecha", codigo_funcion("sem_separar"), codigo_funcion("sem_layout"))
    primero <- c(primero, "layout = sem_layout(nodes$nombre, links, latentes)")
  }
  list(lineas = lineas, fun = "netCoin", primero = primero, args = args,
       despues = c(paste0("red$options$note <- ", r_valor(net$options$note)),
                   "# caring2 dibuja las flechas negativas en azul y las positivas en naranja; aquí salen en rojo y",
                   "# verde: para cambiarlo, pulsa la barra de color del gráfico y elige la escala azul-blanco-naranja"))
}

# Árbol de segmentación: se preparan los datos como arbol_build() y se llama a mchaid o maid
codigo_arbol <- function(d, s, net) {
  a <- attr(net, "arbol")
  dep <- s$dep
  vars <- setdiff(as.character(unlist(s$vars)), dep)
  w <- if (nzchar(s$weight %||% "")) s$weight
  nombres <- make.unique(unname(vapply(c(dep, vars), function(v) var_label(d, v), "")), sep = " ")
  args <- a$args
  fun <- if (a$metodo == "AID") "maid" else "mchaid"
  dibujo <- compact(c(list(main = a$main, note = a$note, language = idioma()), a$grafico))
  lista <- function(x) paste(names(x), vapply(x, r_valor, ""), sep = " = ", collapse = ", ")
  paste(c(paste0("# Árbol de segmentación generado con caring2 (mchaid::", fun, ")"),
    "# Ejecuta antes el script de preparación de datos, que deja `datos`.", "library(mchaid)", "",
    paste0("dd <- as.data.frame(datos)[", r_texto(c(dep, vars)), "]"),
    "for (v in names(dd)) if (is.character(dd[[v]])) dd[[v]] <- factor(dd[[v]])",
    if (!is.null(w)) paste0("pesos <- as.numeric(", col(w), ")"),
    paste0("ok <- !is.na(dd[[1]])", if (!is.null(w)) " & !is.na(pesos) & pesos > 0",
           if (!isTRUE(s$missing)) " & complete.cases(dd)"),
    "dd <- droplevels(dd[ok, , drop = FALSE])",
    "# En el árbol se ven las etiquetas",
    paste0("names(dd) <- ", r_texto(nombres)),
    if (!is.null(w)) c("# mchaid toma los pesos como número de casos: se ajustan para que sumen los de la muestra",
                       "dd$.peso <- pesos[ok] / mean(pesos[ok])"),
    "", "set.seed(1)   # los empates se deshacen al azar",
    paste0("arbol <- ", fun, "(`", nombres[1], "` ~ ", if (is.null(w)) "." else ". - .peso", ", data = dd, ",
           if (!is.null(w)) "weights = .peso, ", lista(args), ")"),
    "", paste0("plot(arbol, ", lista(dibujo), ")"),
    paste0("tree_html(arbol, ", lista(dibujo), ")   # el interactivo, en el navegador"),
    "", "summary(arbol, definitions = TRUE)",
    if (a$metodo == "CHAID") "classification(arbol)",
    if (is.null(w)) c("set.seed(1)", "importance(arbol, nrep = 20L)")), collapse = "\n")
}

# «Código R» de la red que se ve. `net` es la red ya calculada (si falta, se calcula).
net_code <- function(s, d, net = NULL) {
  if (s$type == "multiple") return(codigo_incidencias(d, s))
  hecha <- function() net %||% suppressWarnings(net_build(d, s))
  if (s$type == "arbol") return(codigo_arbol(d, s, hecha()))
  x <- switch(s$type,
    factorial = codigo_nube(d, s, if (length(comunidades_pedidas(s))) hecha()),
    regresion = codigo_regresion(d, s),
    evolucion = codigo_evolucion(d, s),
    trayectorias = codigo_sem(d, s, hecha()),
    codigo_red_simple(s))
  if (s$type %in% c("coincidencias", "correlaciones", "loglineal", "regresion", "trayectorias") && !identical(s$labels, "original")) {
    x$despues <- c(x$despues, r_rotulos(d, s, hecha()))
  }
  titulo <- switch(s$type, evolucion = "Evolución temporal generada con caring2 (netCoin::timeCoin)",
                   trayectorias = "Modelo de ecuaciones estructurales generado con caring2 (lavaan + netCoin)",
                   paste0("Red generada con caring2 (netCoin::", x$fun, ")"))
  paste(c(paste0("# ", titulo), "# Ejecuta antes el script de preparación de datos, que deja `datos`.",
          if (s$type == "trayectorias") "library(lavaan)", "library(netCoin)", "",
          x$lineas, if (length(x$lineas)) "", r_llamada(x$fun, x$args, x$primero),
          if (length(x$despues)) c("", x$despues),
          if (s$type != "evolucion") "plot(red)  # abre la red en el navegador" else "red"), collapse = "\n")
}

# La versión corta: la misma llamada que hace la pantalla, con caring2 instalado.
net_code_caring <- function(s, d) {
  esp <- s[setdiff(names(s), c("auto_title", "signif", "pmax"))]
  vacio <- function(x) !length(x) || (is.atomic(x) && all(is.na(x) | !nzchar(as.character(x))))
  esp <- esp[!vapply(esp, vacio, logical(1))]
  if (!s$type %in% c("factorial", "arbol")) esp$pmax <- net_pmax(s)
  esp$metodo <- NULL
  ids <- as.character(unlist(s$vars))
  conj <- sub("^mr:", "", ids[startsWith(ids, "mr:")])
  paste(c(paste0("# ", if (s$type == "trayectorias") "Modelo" else if (s$type == "arbol") "Árbol" else "Red", " con caring2: la misma llamada que hace la aplicación"),
    "# Ejecuta antes el script de preparación de datos, que deja `datos`.",
    if (length(conj)) c("", "# Los conjuntos de respuesta múltiple que se usan, anotados en los datos",
                        paste0("attr(datos, \"mrsets\") <- ", r_valor(mrsets(d)[conj]))),
    "",
    if (s$type == "factorial") "set.seed(1)   # con muestra, conglomerados o puntos separados hay azar",
    paste0("red <- caring2:::net_build(datos, list(\n  ",
           paste(names(esp), vapply(esp, r_valor, ""), sep = " = ", collapse = ",\n  "), "))"),
    if (s$type == "arbol") "plot(red, language = \"es\")" else "plot(red)  # abre la red en el navegador"), collapse = "\n")
}
