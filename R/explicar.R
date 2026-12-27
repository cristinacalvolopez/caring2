# «Sobre tus datos» --------------------------------------------------------------------------------
# Explicación del resultado que se está viendo (en Explorar y en Analizar): qué variables entran y con
# qué papel, cómo leer la tabla y el gráfico o la red, y qué significa cada estadístico calculado,
# con sus valores. Se abre desde el botón «Sobre tus datos» de cada resultado.

ex_sec <- function(titulo, ...) {
  cont <- Filter(Negate(is.null), list(...))
  if (!length(cont)) return(NULL)
  tags$section(class = "c-about-sec", tags$h3(titulo), cont)
}
ex_p <- function(...) p(HTML(paste0(...)))
ex_var <- function(d, v) {
  if (is.null(v) || !nzchar(v)) return("")
  if (startsWith(v, "mr:")) {
    s <- mrsets(d)[[sub("^mr:", "", v)]]
    return(paste0("<strong>", htmltools::htmlEscape(if (is.null(s)) v else mr_label(s)), "</strong> (respuesta múltiple)"))
  }
  l <- var_label(d, v)
  paste0("<strong>", htmltools::htmlEscape(l), "</strong>", if (!identical(l, v)) paste0(" <code>", htmltools::htmlEscape(v), "</code>") else "")
}
ex_vars <- function(d, vs) paste(vapply(vs, function(v) ex_var(d, v), ""), collapse = ", ")
fuerza_v <- function(v) if (is.na(v)) "" else paste0(" (relación ", strength(v), ")")

# Qué muestra cada tipo de gráfico de Explorar
chart_text <- c(
  barras_h = "Cada barra es una categoría y su longitud, el porcentaje de casos.",
  barras_v = "Cada barra es una categoría y su altura, el porcentaje de casos.",
  sectores = "Cada sector es una categoría; su tamaño es su parte del total (todo el círculo es el 100%).",
  anillo = "Cada trozo del anillo es una categoría; su tamaño es su parte del total (todo el anillo es el 100%).",
  puntos = "Cada punto marca el porcentaje de una categoría; la línea lo une con el cero.",
  histograma = "Cada barra agrupa los casos con valores en un intervalo; su altura es el número de casos. La línea discontinua es la media.",
  hist_dens = "Las barras agrupan los valores en intervalos y la curva suaviza su forma (densidad). La línea discontinua es la media.",
  densidad = "La curva muestra dónde se concentran los valores: más alta donde hay más casos. La línea discontinua es la media.",
  caja = "La caja va del percentil 25 al 75 (la mitad central de los casos), la raya de dentro es la mediana y el rombo, la media. Los bigotes llegan a los valores normales y los puntos sueltos son valores alejados.",
  violin = "La anchura del violín indica cuántos casos tienen cada valor; dentro hay una caja con la mediana y la mitad central de los casos.",
  agrupadas = "Las barras de cada grupo se ponen una al lado de otra para comparar porcentajes entre grupos.",
  apiladas = "Cada barra es un grupo y sus trozos, cómo se reparte entre las categorías (cada barra suma 100%).",
  calor = "Cada casilla es una combinación de categorías; cuanto más oscura, mayor el porcentaje.",
  burbujas = "Cada burbuja es una combinación de categorías; su tamaño es el porcentaje.",
  mosaico = "El ancho de cada columna es el peso de su grupo y el alto de cada bloque, el porcentaje dentro del grupo: el área es proporcional al número de casos.",
  medias = "Cada punto es la media de un grupo y las barras, su intervalo de confianza del 95%: si dos intervalos no se solapan, las medias probablemente difieren.",
  densidades = "Una curva por grupo: permite comparar dónde se concentran los valores en cada grupo.",
  recta = "Cada punto es un caso; la recta resume la tendencia lineal (con su margen de error sombreado).",
  curva = "Cada punto es un caso; la curva resume la tendencia sin suponer que sea recta.",
  densidad2d = "La cuadrícula cuenta los casos de cada zona: más oscura donde hay más casos.",
  tramos = "Cada punto es la media de la variable vertical en un décimo de la horizontal, con su intervalo de confianza del 95%.")

# El párrafo que avisa de que las categorías se han ordenado por frecuencia (nada con el orden de los datos).
ex_orden <- function(spec) {
  if (!(spec$orden %||% "original") %in% c("desc", "asc")) return(NULL)
  ex_p("Las categorías van ordenadas <strong>", if (identical(spec$orden, "desc")) "de más a menos" else "de menos a más",
       " frecuentes</strong>, y no en el orden de los datos",
       if (!isFALSE(spec$finales)) ", salvo «NS/NC», «Otros» y similares, que van al final" else "",
       ". ", if (isTRUE(spec$ordinales)) "También se han ordenado las variables ordinales, aunque su escala tiene un orden propio."
             else "Las variables ordinales conservan el orden de su escala.")
}

explain_explore <- function(d, spec, r) {
  if (is.null(r) || !is.null(r$error)) return(p("No hay ningún resultado que explicar."))
  modo <- spec$mode %||% "one"
  pond <- if (!length(spec$weight) || !nzchar(spec$weight)) ""
    else if (identical(r$kind, "cruces") && isFALSE(spec$ponderado)) paste0(" Has elegido ver los datos <strong>sin ponderar</strong>: ",
      "cada caso cuenta como uno, sin aplicar los pesos de ", ex_var(d, spec$weight), ".")
    else paste0(" Los resultados están ponderados por ", ex_var(d, spec$weight),
      ": cada caso cuenta según su peso, para que la muestra se parezca a la población.")
  # las tablas con varias variables a la vez tienen su propia explicación
  if (identical(r$kind, "super")) return(explain_super(d, spec, r, pond))
  if (modo == "two" && identical(r$kind, "cruces")) return(explain_cruces(d, spec, r, pond))
  k <- r$kind %||% (if (modo == "one") chart_kind(d, spec$v1) else chart_kind(d, spec$v1, spec$v2))
  if (modo == "three") k <- r$grafico %||% "tres"              # el gráfico por paneles que acompaña a la tabla, si lo hay
  que <- switch(modo,
    one = ex_p("Se describe una variable: ", ex_var(d, spec$v1), ".", pond),
    two = ex_p("Se cruzan dos variables: ", ex_var(d, spec$v1), " (en filas) y ", ex_var(d, spec$v2), " (en columnas).", pond),
    {
      l <- cruces_lados(d, spec$filas %||% spec$v1, spec$columnas %||% spec$v2)     # como salen en la tabla
      ex_p("Se cruzan ", ex_vars(d, l$filas), " (filas) y ", ex_vars(d, l$columnas), " (columnas) por separado dentro de cada ",
           "categoría de ", ex_var(d, spec$v3), ", la <em>variable de control</em>.", pond)
    })
  pct <- spec$pct %||% "col"
  porcentajes <- list(
    col = "Porcentajes <strong>verticales</strong>: cada columna suma 100%. Para ver si hay relación, compara los porcentajes de una misma fila entre columnas.",
    row = "Porcentajes <strong>horizontales</strong>: cada fila suma 100%. Para ver si hay relación, compara los porcentajes de una misma columna entre filas.",
    total = "Porcentajes <strong>sobre el total</strong>: todas las casillas juntas suman 100%.")
  tabla <- if (modo == "three") ex_p(
    "La <strong>variable de control</strong> abarca a las columnas: bajo cada una de sus categorías está la tabla hecha solo con sus casos. ",
    "Si no caben todas en la pantalla, hay una pestaña por categoría (el Excel las lleva todas). ",
    switch(spec$estadistico %||% c(col = "pct_col", row = "pct_row", total = "pct_tot")[[pct]],
           pct_col = porcentajes$col, pct_row = porcentajes$row, pct_tot = porcentajes$total, "Cada casilla es el número de casos."),
    " La columna <strong>Total</strong> resume los casos de su bloque. De las variables numéricas se dan la media y la desviación típica. ",
    "Los casos sin dato en la variable de control no se usan.",
    if (!identical(spec$todos %||% "no", "no")) paste0(
      " El bloque <strong>Todos</strong> junta los casos de todas las categorías de control; sus pruebas son distintas ",
      "(se explican en «Los estadísticos»)."))
  else switch(k,
    cat = ex_p("Una fila por categoría: <strong>n</strong> es el número de casos, <strong>%</strong> el porcentaje sobre todos los casos ",
               "y <strong>% válido</strong> el porcentaje sin contar los perdidos (no respuesta)."),
    num = ex_p("Resumen de la variable: la <strong>media</strong> (promedio), la <strong>mediana</strong> (deja la mitad de los casos por debajo), ",
               "la <strong>desviación típica</strong> (cuánto se alejan los casos de la media, en las mismas unidades), los percentiles 25 y 75 ",
               "(entre ellos está la mitad central de los casos) y los valores mínimo y máximo."),
    catcat = ex_p(porcentajes[[pct]],
      " La fila o columna <strong>Total</strong> es la distribución de todos los casos juntos, y <strong>n</strong> el número de casos de cada grupo."),
    numcat = ex_p("Para cada grupo, el número de casos (<strong>n</strong>), la <strong>media</strong>, la <strong>mediana</strong> y la ",
                  "<strong>desviación típica</strong> de la variable numérica. Compara las medias entre grupos."),
    numnum = ex_p("Las correlaciones entre las dos variables, entre −1 y 1: cerca de 0, sin relación; positiva, aumentan juntas; ",
                  "negativa, cuando una sube la otra baja. <strong>Pearson (r)</strong> mide la relación en línea recta y <strong>Spearman (ρ)</strong> ",
                  "cualquier relación que siempre suba o siempre baje."),
    mr = ex_p("En una pregunta de respuesta múltiple cada caso puede marcar varias opciones. <strong>% de casos</strong> es la parte de los casos que ",
              "marca cada opción (suma más de 100%); <strong>% de respuestas</strong> reparte el total de marcas (suma 100%)."),
    mrcat = ex_p("Para cada grupo, el porcentaje de casos que marca cada opción; las columnas suman más de 100% porque se pueden marcar varias. ",
                 "Los asteriscos de una casilla señalan que el porcentaje de ese grupo difiere más de lo que cabría esperar por azar."),
    mrmr = ex_p("Cada fila es una opción del primer conjunto y cada columna, una del segundo. La casilla es el porcentaje de los casos que marcan la opción de la fila ",
                "y también la de la columna; las filas suman más de 100% porque se pueden marcar varias. La fila <strong>Total</strong> es el porcentaje de todos los casos que marca cada opción de las columnas."),
    mrnum = ex_p("Para cada opción, el resumen de la variable numérica entre los casos que la marcan: número de casos (<strong>n</strong>), <strong>media</strong>, ",
                 "<strong>mediana</strong> y <strong>desviación típica</strong>, y la media de quienes no la marcan para comparar. Un mismo caso aparece en todas las opciones que marca."),
    NULL)
  graf <- if (!is.null(r$plot) && !is.null(spec$chart %||% NULL) && spec$chart %in% names(chart_text)) ex_p(chart_text[[spec$chart]])
          else if (!is.null(r$plot)) {
            ch <- unname(chart_choices(k)[1])
            if (length(ch) && ch %in% names(chart_text)) ex_p(chart_text[[ch]])
          }
  est <- switch(k,
    catcat = {
      t <- r$test
      if (is.null(t)) NULL else tagList(
        ex_p("<strong>χ² = ", fmt_num(t$statistic), "</strong> con ", t$df, " grados de libertad. Compara la tabla con la que habría si las variables ",
             "no tuvieran nada que ver: cuanto mayor, más se aleja de esa independencia.",
             if (isTRUE(t$weighted)) " Como los datos están ponderados, la p se calcula con la corrección de Rao-Scott, que tiene en cuenta los pesos." else ""),
        ex_p("<strong>", p_txt(t$p), "</strong>: probabilidad de encontrar una relación así de grande por azar si no existiera. ",
             if (isTRUE(t$p < 0.05)) "Como es menor que 0,05, la relación es <strong>estadísticamente significativa</strong>."
             else "Como no es menor que 0,05, no hay pruebas suficientes de relación."),
        ex_p("<strong>V de Cramér = ", fmt_num(t$v), "</strong>", fuerza_v(t$v), ": mide la fuerza de la relación de 0 (ninguna) a 1 (total). ",
             "Hasta 0,10 es muy débil, hasta 0,30 débil, hasta 0,50 moderada y por encima, fuerte."),
        if (any(t$expected < 5)) ex_p("Hay casillas con menos de 5 casos esperados: con tan pocos casos el χ² es menos fiable; conviene agrupar categorías."))
    },
    numcat = {
      a <- r$anova
      if (is.null(a)) NULL else {
        eta <- a[1, "Sum Sq"] / sum(a[, "Sum Sq"])
        tagList(
          ex_p("<strong>ANOVA: F = ", fmt_num(a[1, "F value"]), "</strong> (", a[1, "Df"], " y ", a[2, "Df"], " grados de libertad). Compara la diferencia ",
               "entre las medias de los grupos con la variación dentro de cada grupo."),
          ex_p("<strong>", p_txt(a[1, "Pr(>F)"]), "</strong>: ", if (isTRUE(a[1, "Pr(>F)"] < 0.05)) "al menos un grupo tiene una media distinta de los demás (diferencia estadísticamente significativa)."
               else "no hay pruebas suficientes de que las medias sean distintas."),
          ex_p("<strong>η² = ", fmt_num(eta, 3), "</strong>: parte de la variación de la variable que se explica por los grupos ",
               "(0,01 pequeña, 0,06 media, 0,14 o más grande)."))
      }
    },
    numnum = ex_p("La columna <strong>p</strong> indica si cada correlación es estadísticamente significativa (menor que 0,05). ",
                  "Una correlación no implica causa: solo que las variables varían juntas."),
    catcat3 = , numcat3 = , tres = explain_tres(spec, r),
    mrcat = ex_p("En cada casilla se compara, con una prueba t, el porcentaje de ese grupo con el de los demás grupos juntos (o con el ",
                 "total, si así se elige): * p < 0,05, ** p < 0,01, *** p < 0,001; en naranja, por encima, y en azul, por debajo."),
    mrnum = ex_p("Para cada opción se compara, con una prueba t, la media de quienes la marcan con la de quienes no (o con la del total, ",
                 "si así se elige): * p < 0,05, ** p < 0,01, *** p < 0,001; en naranja, por encima, y en azul, por debajo."),
    NULL)
  tagList(
    ex_sec("Qué se analiza", que, if (!k %in% c("num", "numnum")) ex_orden(spec)),
    ex_sec("Cómo leer la tabla", tabla),
    ex_sec("Cómo leer el gráfico", graf),
    ex_sec("Los estadísticos", est,
           if (modo != "three" && nzchar(r$stats %||% "")) div(class = "c-about-res", tags$strong("Resultado: "), r$stats)))
}

# Tabla conjunta: «Una variable» con varias elegidas. Solo se explica lo que la tabla lleva (tipos y filas opcionales).
explain_super <- function(d, spec, r, pond) {
  tipos <- vapply(spec$vars, function(v) {
    if (startsWith(v, "mr:")) "mr" else if (is.factor(d[[v]])) "cat" else if (is.numeric(d[[v]])) "num" else "txt"
  }, "")
  usadas <- spec$vars[tipos != "txt"]                         # las de texto no entran en la tabla
  roles <- r$raw$rol
  tagList(
    ex_sec("Qué se analiza",
      ex_p("Se resumen ", length(usadas), if (length(usadas) == 1) " variable" else " variables, <strong>cada una por separado</strong>,",
           " en una sola tabla: ", ex_vars(d, usadas), ".", pond),
      if (length(r$saltadas)) ex_p("No se incluyen, por ser de texto: ", htmltools::htmlEscape(paste(r$saltadas, collapse = ", ")), "."),
      if (any(tipos %in% c("cat", "mr"))) ex_orden(spec)),
    ex_sec("Cómo leer la tabla",
      ex_p("Cada variable empieza con una fila que lleva su nombre. La columna <strong>n</strong> es el número de casos",
           if (length(spec$weight) && nzchar(spec$weight)) " (ponderados)", "."),
      if ("cat" %in% tipos) ex_p("En las variables <strong>categóricas</strong> hay una fila por categoría: en <strong>% / Media</strong> va su ",
                                 "porcentaje sobre todos los casos y en <strong>% válido</strong>, sin contar los perdidos."),
      if ("num" %in% tipos) ex_p("Cada variable <strong>numérica</strong> ocupa una fila: <strong>n</strong> son los casos con dato, en ",
                                 "<strong>% / Media</strong> va la media (el promedio) y en <strong>Desv. típica</strong>, cuánto se alejan ",
                                 "los casos de la media, en sus mismas unidades."),
      if ("mr" %in% tipos) ex_p("En los <strong>conjuntos de respuesta múltiple</strong> hay una fila por opción: cuántos casos la marcan, ",
                                "su porcentaje sobre todos los casos y sobre los que responden. Suman más de 100% porque se puede marcar más de una."),
      if ("perdidos" %in% roles) ex_p("La fila <strong>Perdidos</strong> son los casos sin dato en esa variable (no respuesta)."),
      if ("total" %in% roles) ex_p("La fila <strong>Total</strong> son todos los casos de la variable, incluidos los perdidos."),
      if (isTRUE(spec$listwise)) ex_p("Solo se usan los casos con dato en <strong>todas</strong> las variables, así que n es el mismo en ",
                                      "todas y no hay perdidos.")),
    ex_sec("Los estadísticos",
      ex_p("Esta tabla solo describe las variables: no lleva pruebas de relación entre ellas. Para saber si dos variables están ",
           "relacionadas, crúzalas en «Dos variables».")))
}

# Tabla amplia de «Dos variables»: varias en filas o en columnas. Las pruebas y las marcas que se explican son las que
# la tabla lleva de verdad en la vista elegida.
explain_cruces <- function(d, spec, r, pond) {
  estadistico <- spec$estadistico %||% "pct_col"
  tipos_filas <- vapply(r$cubo$filas, function(b) b$tipo, "")
  tipos_cols <- vapply(r$cubo$columnas, function(b) b$tipo, "")
  hay_mr <- "mr" %in% c(tipos_filas, tipos_cols)

  lectura <- switch(estadistico,
    pct_col = paste0("Porcentajes <strong>verticales</strong>: dentro de cada bloque, cada columna suma 100%. Para ver si hay relación, ",
                     "compara los porcentajes de una misma fila entre las categorías de una variable de las columnas."),
    pct_row = paste0("Porcentajes <strong>horizontales</strong>: en cada fila, las categorías de cada variable de las columnas suman 100%. ",
                     "Para ver si hay relación, compara los porcentajes de una misma columna entre las filas de un bloque."),
    pct_tot = paste0("Porcentajes <strong>sobre el total</strong>: en cada cruce de una variable de las filas con una de las columnas, ",
                     "todas sus casillas juntas suman 100%."),
    "Cada casilla es el número de casos (<strong>frecuencias</strong>).")
  tagList(
    ex_sec("Qué se analiza",
      ex_p("Se cruza cada variable de las filas con cada variable de las columnas, de dos en dos.", pond),
      ex_p("En las filas: ", ex_vars(d, spec$filas), "."),
      ex_p("En las columnas: ", ex_vars(d, spec$columnas), "."),
      ex_orden(spec)),
    ex_sec("Cómo leer la tabla",
      ex_p("Arriba está cada variable de las columnas, con sus categorías debajo; a la izquierda, un bloque de filas por cada variable, ",
           "que empieza con su nombre. La columna <strong>Total</strong> ",
           if (estadistico == "pct_row") "lleva el número de casos de cada fila."
           else "resume todos los casos con dato en la variable de las filas."),
      ex_p(lectura),
      if (hay_mr) ex_p("En los conjuntos de respuesta múltiple un caso puede estar en varias filas o columnas a la vez",
                       if (estadistico == "n") "." else ", así que en sus cruces los porcentajes pueden sumar más de 100%."),
      if ("num" %in% tipos_filas) ex_p(switch(estadistico,
        pct_col = paste0("De las variables <strong>numéricas</strong> se dan, en cada columna, la media (el promedio) y la desviación típica ",
                         "(cuánto se alejan los casos de la media)."),
        n = "De las variables <strong>numéricas</strong> se dan los casos con dato.",
        "Las variables <strong>numéricas</strong> no salen en esta vista: solo en los porcentajes verticales y en las frecuencias.")),
      if (length(spec$columnas) > 1) ex_p("Encima de la tabla se eligen las variables de las columnas que se ven; el Excel y el CSV ",
                                          "las llevan todas.")),
    ex_sec("Los estadísticos", ex_pruebas(spec, r, estadistico)))
}

# Qué significan las pruebas y las marcas de una tabla amplia: solo las que la tabla lleva de verdad en la vista
# elegida. Sirve para «Dos variables» y, con variable de control, para «Tres variables».
ex_pruebas <- function(spec, r, estadistico) {
  cubo <- r$cubo
  control <- if (!is.null(cubo$control)) paste0("<strong>", htmltools::htmlEscape(cubo$control$label), "</strong>")
  tipos_filas <- vapply(cubo$filas, function(b) b$tipo, "")
  tipos_cols <- vapply(cubo$columnas, function(b) b$tipo, "")
  hay_mr <- "mr" %in% c(tipos_filas, tipos_cols)
  etiquetas <- r$table[[1]][attr(r$table, "roles") %in% c("chi", "sig", "v")]     # las filas de prueba que hay
  chi <- "χ²" %in% etiquetas; anova <- "F (ANOVA)" %in% etiquetas; sig <- "Sig." %in% etiquetas
  v <- "V de Cramér" %in% etiquetas; eta <- "Eta" %in% etiquetas
  chi_i <- "χ² de interacción" %in% etiquetas; f_i <- "F de interacción" %in% etiquetas
  sig_i <- "Sig. de la interacción" %in% etiquetas
  dagas <- !is.null(attr(r$table, "inter_celdas"))
  interaccion <- chi_i || f_i || sig_i || dagas
  marcas <- !is.null(attr(r$table, "sig_celdas"))
  con_ast <- isTRUE(attr(r$table, "sig_ast"))
  ponderado <- isTRUE(cubo$ponderado) && !isFALSE(spec$ponderado)
  n_pruebas <- length(cubo$filas) * length(cubo$columnas) * max(1, length(cubo$grupos))
  # qué quieren decir «.a», «c» y «d» junto a una significación
  avisos <- paste0(" <code>.a</code> indica que no se puede calcular",
                   if (chi || chi_i) "; <code>c</code> y <code>d</code>, que hay pocos casos esperados en algunas casillas y la prueba es menos fiable",
                   ".")

  tagList(
    if (chi || anova) {
      if (is.null(control)) ex_p("Cada prueba cruza una variable de las filas con una de las columnas, así que hay una por cada pareja; su ",
                                 "valor aparece bajo la primera categoría de la variable de las columnas.")
      else ex_p("Cada prueba cruza una variable de las filas con una de las columnas <strong>solo con los casos de una categoría</strong> de ",
                control, ": hay una por cada pareja y categoría, y su valor aparece en su bloque, bajo la primera categoría de la ",
                "variable de las columnas.")
    },
    if (!is.null(control) && (chi || anova || marcas)) ex_p(
      "Para saber qué papel tiene ", control, ", compara lo que ves en cada categoría con el cruce sin controlar (en «Dos ",
      "variables»). Si la relación sigue parecida, no se debe a ", control, "; si se debilita o desaparece en todas, ", control,
      " la explicaba (al menos en parte); y si es distinta de una categoría a otra, la modifica (hay <strong>interacción</strong>)."),
    if (chi) ex_p("<strong>χ²</strong>: compara la tabla de la pareja con la que habría si las dos variables no tuvieran nada ",
                  "que ver: cuanto mayor, más se aleja de esa independencia.",
                  if (ponderado) " Como los datos están ponderados, la p se calcula con la corrección de Rao-Scott, que tiene en cuenta los pesos."),
    if (anova) ex_p("<strong>F (ANOVA)</strong>: en las variables numéricas, compara la diferencia entre las medias de las columnas con la ",
                    "variación dentro de cada una."),
    if (sig) ex_p("<strong>Sig.</strong>: la p, probabilidad de encontrar una relación así de grande por azar si no existiera. Con * es menor ",
                  "que 0,05: la relación es <strong>estadísticamente significativa</strong>.", avisos),
    if (v) ex_p("<strong>V de Cramér</strong>: fuerza de la relación, de 0 (ninguna) a 1 (total). Hasta 0,10 es muy débil, hasta 0,30 débil, ",
                "hasta 0,50 moderada y por encima, fuerte."),
    if (eta) ex_p("<strong>Eta</strong>: en las numéricas, la fuerza de la relación, de 0 (las medias de las columnas son iguales) a 1."),
    if (estadistico == "pct_col" && hay_mr) ex_p("Los conjuntos de respuesta múltiple no llevan χ², porque sus opciones no se excluyen ",
                                                  "entre sí."),
    if (marcas) ex_p("Las casillas ", if (con_ast) "con <strong>asteriscos</strong>" else "en <strong>cursiva</strong>", " difieren ",
                     attr(r$table, "sig_texto"), if (!is.null(control)) " (dentro de su bloque)",
                     " más de lo que cabría esperar por azar",
                     if (con_ast) paste0(" (* p < 0,05, ** p < 0,01, *** p < 0,001): en naranja si están por encima y en azul si están ",
                                         "por debajo.")
                     else " (p < 0,05). Pasa el ratón por una de ellas para saber si está por encima o por debajo."),
    if (interaccion) ex_p("En el bloque <strong>Todos</strong> las pruebas no son las de dos variables, sino de <strong>interacción</strong>: ",
                          "contrastan que la relación entre filas y columnas es igual en todas las categorías de ", control, "."),
    if (chi_i) ex_p("<strong>χ² de interacción</strong>: compara los casos observados con los que habría si la relación fuera la ",
                    "misma en todas las categorías (modelo log-lineal sin la interacción de las tres variables): cuanto mayor, más cambia ",
                    "de una categoría a otra."),
    if (f_i) ex_p("<strong>F de interacción</strong>: en las numéricas, contrasta si las diferencias de medias entre las columnas son las ",
                  "mismas en todas las categorías (análisis de varianza)."),
    if (sig_i) ex_p("<strong>Sig. de la interacción</strong>: la p de esa prueba. Con * (menor que 0,05) la relación <strong>cambia</strong> ",
                    "según ", control, "; sin él, no hay pruebas de que cambie.", if (!sig) avisos),
    if (dagas) ex_p("Las casillas ", if (con_ast) "con <strong>†</strong> (†† y †††: p < 0,01 y 0,001)" else "en <strong>cursiva</strong> del bloque «Todos»",
                    " son aquellas en las que el exceso o defecto no es igual en todas las categorías."),
    if (interaccion && isTRUE(spec$medio)) ex_p("Antes de las pruebas de interacción se ha sumado 0,5 a las casillas vacías, porque los ",
                                                "modelos log-lineales se comportan peor con ceros."),
    if (!is.null(control) && !interaccion && (chi || anova)) ex_p(
      "Aunque la relación salga significativa en unas categorías y en otras no, eso <strong>no basta</strong> para decir que cambia ",
      "(puede haber menos casos en unas). Para contrastarlo, muestra el bloque <strong>Todos</strong>."),
    if ((chi || anova) && n_pruebas > 1) ex_p("Al hacer muchas pruebas a la vez, alguna puede salir significativa por puro azar: ",
      "fíjate también en la fuerza de cada relación", if (interaccion) " y mira primero la prueba de toda la tabla antes que las casillas", "."),
    if (estadistico != "pct_col" && any(tipos_cols != "mr")) {
      ex_p("El χ², su significación", if (is.null(control)) " y la V de Cramér" else ", la V de Cramér y las pruebas de interacción",
           " se ven en los porcentajes verticales.")
    } else if (!(chi || anova || sig || v || eta || marcas || interaccion)) ex_p("Con las opciones elegidas, la tabla no lleva pruebas."))
}

# «Tres variables»: qué es cada estadístico de la tabla y, con una variable a cada lado, lo que sale en tus datos.
explain_tres <- function(spec, r) {
  estadistico <- spec$estadistico %||% c(col = "pct_col", row = "pct_row", total = "pct_tot")[[spec$pct %||% "col"]]
  tagList(ex_pruebas(spec, r, estadistico), ex_valores_control(spec, r))
}

# La prueba de cada categoría de control, ya interpretada (con una variable en filas y una en columnas). Si la tabla
# enseña el bloque «Todos», también la de interacción.
ex_valores_control <- function(spec, r) {
  cubo <- r$cubo
  if (length(cubo$filas) != 1 || length(cubo$columnas) != 1) return(NULL)
  f <- cubo$filas[[1]]; col <- cubo$columnas[[1]]
  if (f$tipo == "mr" || col$tipo == "mr") return(NULL)
  s <- if (isTRUE(cubo$ponderado) && !isFALSE(spec$ponderado)) "w" else "sp"
  num <- f$tipo == "num"
  poco <- function(z) if (z$marca %in% c("c", "d", "c,d")) " Hay pocos casos esperados en algunas casillas: la prueba es poco fiable."
  pr <- lapply(cubo$grupos, function(g) g$filas[[1]]$cruces[[1]][[paste0("prueba_", s)]])
  valida <- vapply(pr, function(z) !is.null(z) && !is.na(z$p), TRUE)
  linea <- function(nivel) {
    z <- pr[[nivel]]
    tags$li(HTML(paste0("<strong>", htmltools::htmlEscape(nivel), "</strong>: ",
      if (!valida[[nivel]]) "no se puede calcular." else paste0(
        if (num) "F = " else "χ² = ", fmt_num(z$statistic), ", ", p_txt(z$p), ", ", if (num) "Eta = " else "V = ", fmt_num(z$v),
        if (z$p < 0.05) paste0(": <strong>significativa</strong>", if (!num) paste0(", relación ", strength(z$v)))
        else ": no significativa", ".", poco(z)))))
  }
  n_sig <- sum(vapply(pr[valida], function(z) z$p < 0.05, TRUE))
  inter <- if (!identical(spec$todos %||% "no", "no")) cubo$inter$pruebas[[f$var]][[col$var]][[s]]$global
  tagList(
    ex_p("<strong>En tus datos</strong>, la relación es significativa en <strong>", n_sig, " de ", sum(valida),
         "</strong> categorías de <strong>", htmltools::htmlEscape(cubo$control$label), "</strong>:"),
    tags$ul(lapply(names(pr), linea)),
    if (!is.null(inter) && !is.na(inter$p)) ex_p(
      "<strong>Interacción</strong>: ", if (num) "F = " else "χ² = ", fmt_num(inter$statistic), ", ", p_txt(inter$p), ": ",
      if (inter$p < 0.05) "la relación <strong>cambia</strong> de una categoría a otra."
      else "<strong>no hay pruebas</strong> de que la relación cambie de una categoría a otra.", poco(inter)))
}

# Redes --------------------------------------------------------------------------------------------
explain_network <- function(d, spec, net) {
  if (is.null(net) || is.null(spec)) return(p("Crea primero una red."))
  t <- spec$type
  sm <- net_summary(net)
  pond <- if (length(spec$weight) && nzchar(spec$weight)) paste0(" Los cálculos están ponderados por ", ex_var(d, spec$weight), ".") else ""
  vars <- spec$vars %||% character()
  # Estadísticos de Coincidencias y Respuesta múltiple (el primero decide los enlaces)
  proc <- if (spec$type %in% c("coincidencias", "multiple")) net_procedures(spec) else "Haberman"
  nombre_med <- function(m) {
    n <- names(similarity_measures)[similarity_measures == m][1]
    if (is.na(n)) m else if (m == "Haberman") "Haberman (residuos ajustados)" else n
  }
  pm <- net_pmax(spec)
  crit <- if (pm >= 1) "; se dibujan todas, sin filtrar por significación"
          else if (pm > 0.05) paste0("; se dibujan con un criterio amplio (p < ", pmax_txt(pm), "), para ver también las relaciones débiles")
          else paste0("; solo se dibujan las <strong>estadísticamente significativas</strong> (p < ", pmax_txt(pm), ")")
  if (isTRUE(spec$bonferroni)) crit <- paste0(crit, ", con la <strong>corrección de Bonferroni</strong> (más exigente cuando hay muchas comparaciones)")
  comunidades <- if (nzchar(spec$community %||% "")) ex_p("Las <strong>comunidades</strong> (método ", spec$community, ") agrupan los nodos más conectados entre sí; ",
                                                         "se pueden ver como zonas de color en la red.")
  filtro_grado <- if (isTRUE(as.numeric(spec$degree %||% 0) > 0)) ex_p("Se ocultan los nodos con menos de ", spec$degree, " enlaces.")
  minimo <- if (isTRUE(as.numeric(spec$min_freq %||% 0) > 0)) ex_p("Solo entran las categorías con al menos ", spec$min_freq, " casos.")
  recuento <- ex_p("La red tiene <strong>", fmt_int(sm$nodes), "</strong> nodos y <strong>", fmt_int(sm$links), "</strong> enlaces.")
  pasa <- ex_p("Pasa el ratón o pulsa sobre un nodo o un enlace para ver sus valores; en el panel de la red puedes buscar, filtrar y cambiar el tamaño y el color.")
  switch(t,
    factorial = {
      tipo <- if (identical(spec$ftype, "pca")) "un <strong>análisis factorial (componentes principales)</strong>, porque las variables activas son cuantitativas"
              else "un <strong>análisis de correspondencias múltiples</strong>, porque las variables activas son cualitativas"
      nc <- tryCatch(parse_nclusters(spec$nclusters), error = function(e) NULL)
      tagList(
        ex_sec("Qué se analiza", ex_p("Se hace ", tipo, ". Variables <strong>activas</strong> (construyen los ejes): ", ex_vars(d, vars), ".", pond),
               if (length(spec$passive)) ex_p("Variables <strong>pasivas</strong> (no influyen en los ejes; se describen sobre ellos): ", ex_vars(d, spec$passive), ".")),
        ex_sec("Cómo leer la nube", ex_p("Cada <strong>punto es un caso</strong>. Los casos que responden de forma parecida quedan cerca; los que responden distinto, lejos. ",
                                         "Los dos ejes resumen las principales diferencias entre los casos."),
               if (length(nc) && !identical(nc, 0L)) ex_p("El <strong>color</strong> indica el <strong>conglomerado</strong>: grupos de casos parecidos entre sí",
                                                         if (is.character(nc)) " (el número de grupos lo elige el propio análisis)" else "", "."),
               pasa),
        ex_sec("Los números", recuento))
    },
    coincidencias = , multiple = {
      que <- if (t == "multiple") ex_p("Se analizan las opciones de ", ex_vars(d, vars), if (length(spec$cross)) paste0(", cruzadas con ", ex_vars(d, spec$cross)) else "", ".", pond)
             else ex_p("Variables: ", ex_vars(d, vars), ". No hay variable dependiente: se busca qué categorías aparecen juntas.", pond)
      tagList(
        ex_sec("Qué se analiza", que, minimo),
        ex_sec("Los nodos", ex_p("Cada <strong>nodo es ", if (t == "multiple") "una opción" else "una categoría", "</strong>",
                                 if (t == "coincidencias") " (por ejemplo, «Mujer (Género)»)" else "", ". Su <strong>tamaño</strong> es el porcentaje de casos que ",
                                 if (t == "multiple") "la marcan" else "la tienen", " y su <strong>color</strong>, ",
                                 if (t == "multiple") "la pregunta o variable a la que pertenece." else "la variable a la que pertenece."),
               comunidades, filtro_grado),
        ex_sec("Los enlaces", ex_p("Una <strong>línea une dos ", if (t == "multiple") "opciones" else "categorías", "</strong> que aparecen juntas en los mismos casos ",
                                   "<strong>más de lo esperado</strong> si fueran independientes", crit, ". La medida es ",
                                   if (length(proc) == 1) paste0(nombre_med(proc), ".")
                                   else paste0(nombre_med(proc[1]), ", con su significación. Cada enlace lleva además: ",
                                               paste(vapply(proc[-1], nombre_med, ""), collapse = ", "), ".")),
               ex_p("Que no haya línea no significa que nunca coincidan, sino que no lo hacen más de lo esperado por azar.")),
        ex_sec("Los números", recuento, pasa))
    },
    correlaciones = tagList(
      ex_sec("Qué se analiza", ex_p("Variables numéricas: ", ex_vars(d, vars), ". Correlación de ",
                                    c(pearson = "Pearson (relación en línea recta)", spearman = "Spearman (por rangos)", kendall = "Kendall (por rangos)",
                                      partial = "Pearson <strong>parcial</strong> (cada pareja, quitando el efecto de las demás variables)",
                                      dcor = "<strong>distancia</strong> corregida del sesgo (cerca de 0 si no hay relación; detecta también relaciones que no son rectas)")[[cor_metodos_spec(spec)[1]]], ".",
                                    if (length(cor_metodos_spec(spec)) > 1)
                                      paste0(" Los enlaces salen de este método; cada enlace lleva además la correlación de: ",
                                             paste(vapply(cor_metodos_spec(spec)[-1], cor_metodo_nombre, ""), collapse = ", "), "."),
                                    pond),
             ex_p(cor_casos_texto(d, spec))),
      ex_sec("Los nodos", ex_p("Cada <strong>nodo es una variable</strong>."), comunidades, filtro_grado),
      ex_sec("Los enlaces", ex_p("Una <strong>línea une dos variables correlacionadas</strong>", crit, ". Su <strong>grosor</strong> y su <strong>color</strong> dependen del valor ",
                                 "de la correlación (entre −1 y 1): positiva si aumentan juntas, negativa si una sube cuando la otra baja."),
             ex_p("Una correlación no implica causa.")),
      ex_sec("Los números", recuento, pasa)),
    loglineal = tagList(
      ex_sec("Qué se analiza", ex_p("Variables: ", ex_vars(d, vars), ". Se ajusta un <strong>modelo log-lineal</strong> de orden ", spec$order %||% 2,
                                    ": estima cómo se asocian las categorías teniendo en cuenta todas las variables a la vez. No hay variable dependiente.", pond)),
      ex_sec("Los nodos", ex_p("Cada <strong>nodo es una categoría</strong>; su <strong>tamaño</strong> es su estimación en el modelo (cuánto pesa esa categoría) ",
                               "y su <strong>color</strong>, la variable a la que pertenece."), comunidades, filtro_grado),
      ex_sec("Los enlaces", ex_p("Una <strong>línea une dos categorías asociadas</strong>", crit, ". Su <strong>grosor</strong> es la estimación de la asociación: ",
                                 "más gruesa cuanto más fuerte. ",
                                 if (isTRUE(spec$twotails)) "Se contrasta por <strong>los dos lados</strong>: las líneas de otro color son asociaciones <strong>negativas</strong>, categorías que se dan juntas menos de lo esperado."
                                 else "Se contrasta por un solo lado: solo se dibujan las asociaciones <strong>positivas</strong>, las que se dan juntas más de lo esperado."),
             if (identical(as.integer(spec$order %||% 2), 3L)) ex_p("Con orden 3 también se estiman asociaciones entre tres categorías a la vez.")),
      ex_sec("Los números", recuento, pasa)),
    regresion = tagList(
      ex_sec("Qué se analiza", ex_p(if (length(spec$dep) > 1) "Variables <strong>dependientes</strong> (las que se quieren explicar, una ecuación para cada una): " else "Variable <strong>dependiente</strong> (la que se quiere explicar): ", ex_vars(d, spec$dep), "."),
             ex_p("Variables <strong>independientes</strong> (explicativas): ", ex_vars(d, setdiff(vars, spec$dep)), ". Cada efecto se mide manteniendo constantes las demás.", pond)),
      ex_sec("Los nodos", ex_p("Los nodos son la variable dependiente y las categorías o variables explicativas; el <strong>color</strong> indica la variable a la que pertenece cada uno."),
             if (!isFALSE(spec$isolated)) ex_p("Los nodos que se quedan <strong>sin ningún enlace visible</strong> no se dibujan.")),
      ex_sec("Los enlaces", ex_p("Una <strong>línea</strong> indica un <strong>efecto sobre la variable dependiente</strong>", crit, ". ",
                                 "Su <strong>color</strong> depende del coeficiente (positivo: la aumenta; negativo: la reduce) y su <strong>grosor</strong>, de la evidencia ",
                                 "del efecto (cuanto menor la p, más gruesa)."),
             if (!isFALSE(spec$hide_neg)) ex_p("Se muestran <strong>solo los efectos positivos</strong>; para ver también los negativos, desmarca «Ocultar los efectos negativos»."),
             if (length(spec$dep) > 1) ex_p("Cada variable dependiente tiene su propia ecuación, con las mismas variables explicativas; los casos con datos perdidos en cualquiera de ellas se excluyen de todas.")),
      ex_sec("La tabla de efectos marginales", ex_p("Debajo de la red, cada fila es una categoría (o una variable numérica) y cada bloque, una variable dependiente. ",
             "«Marg.» es el nivel esperado de la dependiente en esa categoría; «M.Ef.», su diferencia con la base elegida (la media ponderada o la primera categoría de la variable, «vs.»); ",
             "«St.Er.», el error estándar y «sig.», las estrellas de significación. Pulsa el título de una columna para ordenar.")),
      ex_sec("Los números", recuento, pasa)),
    evolucion = tagList(
      ex_sec("Qué se analiza", ex_p("Cada caso (", ex_var(d, spec$name), ") es un periodo que va de ", ex_var(d, spec$start), " a ", ex_var(d, spec$end), "."),
             if (length(spec$group) && nzchar(spec$group)) ex_p("Los casos se agrupan y colorean según ", ex_var(d, spec$group), ".")),
      ex_sec("Cómo leer la línea de tiempo", ex_p("Cada <strong>barra es un caso</strong>, desde su inicio hasta su fin; las barras que se solapan coinciden en el tiempo. ",
                                                  "La banda de arriba resume todo el periodo y debajo se ve cada grupo. Si un caso no tiene fin, llega hasta el último año de los datos."),
             pasa),
      ex_sec("Los números", ex_p("Hay <strong>", fmt_int(sm$nodes), "</strong> periodos."))),
    trayectorias = {
      ps <- tryCatch(sem_parse(spec$model), error = function(e) list())
      dep <- unique(unlist(lapply(Filter(function(p) p$op == "~", ps), `[[`, "lhs")))
      ind <- setdiff(unique(unlist(lapply(Filter(function(p) p$op == "~", ps), `[[`, "rhs"))), dep)
      lat <- unique(unlist(lapply(Filter(function(p) p$op == "=~", ps), `[[`, "lhs")))
      nombre <- function(v) if (v %in% names(d)) ex_var(d, v) else paste0("<strong>", htmltools::htmlEscape(v), "</strong> (latente)")
      lista <- function(vs) paste(vapply(vs, nombre, ""), collapse = ", ")
      fit <- attr(net, "fit_text") %||% ""
      tagList(
        ex_sec("Qué se analiza", ex_p("Un <strong>modelo de ecuaciones estructurales</strong> estimado con lavaan.", pond),
               if (length(dep)) ex_p("Variables <strong>dependientes</strong> (reciben flechas): ", lista(dep), "."),
               if (length(ind)) ex_p("Variables <strong>independientes</strong> (solo salen flechas de ellas): ", lista(ind), "."),
               if (length(lat)) ex_p("Variables <strong>latentes</strong> (no se observan directamente; se miden con sus indicadores): ", lista(lat), ".")),
        ex_sec("Los nodos", ex_p("El <strong>color y la forma</strong> distinguen las variables observadas de las latentes. Pulsa un nodo para ver su <strong>R²</strong>: ",
                                 "la parte de esa variable que explica el modelo (de 0 a 1).")),
        ex_sec("Las flechas", ex_p("Van de la causa supuesta al efecto (o de la variable latente a sus indicadores). El número es el <strong>coeficiente estandarizado (β)</strong>, ",
                                   "entre −1 y 1: más lejos de 0 cuanto más fuerte. El <strong>grosor</strong> también es |β| y el <strong>color</strong>, su signo ",
                                   "(verde, positivo; rojo, negativo)."),
               ex_p("Al pulsar una flecha ves también el coeficiente sin estandarizar (b), su error típico y su p.")),
        ex_sec("El ajuste del modelo", ex_p("Indica si el modelo reproduce bien los datos: el <strong>χ²</strong> debería no ser significativo (p ≥ 0,05), ",
                                            "el <strong>CFI</strong> 0,90 o más (mejor 0,95) y el <strong>RMSEA</strong> 0,08 o menos (mejor 0,05)."),
               if (nzchar(fit)) div(class = "c-about-res", tags$strong("Resultado: "), fit)))
    },
    p("No hay explicación para este tipo de red."))
}

about_modal <- function(contenido) {
  showModal(modalDialog(title = "Sobre tus datos", size = "l", easyClose = TRUE,
                        div(class = "c-about", contenido), footer = modalButton("Cerrar")))
}
