# Comunidades de casos en la nube de puntos (netCoin::addCommunities) ---------------------------------------
# Cada algoritmo marcado añade una columna de grupos a la nube: se comparan los casos en las variables activas,
# se unen los que se parecen (por un parecido mínimo o por vecinos) y se buscan comunidades en esa red.

# El valor es el nombre con el que netCoin llama a la columna («fastGreedy(4)»); addCommunities lo entiende
comunidad_metodos <- c(
  "Louvain" = "louvain", "Leiden" = "leiden", "Walktrap" = "walktrap", "Fast greedy" = "fastGreedy",
  "Propagación de etiquetas" = "labelProp", "Vector propio principal" = "leadingEigen",
  "Edge betweenness (hasta 300 nodos)" = "edgeBetweenness"
)

com_medidas <- c(
  "Coseno (recomendado)" = "cosine", "Correlación de Pearson" = "pearson",
  "Correlación de Spearman" = "spearman", "Correlación de Kendall" = "kendall", "Distancia euclídea" = "euclidean"
)

com_enlaces <- c("Con los que superan un parecido mínimo" = "min", "Con sus vecinos más parecidos" = "k")

# Más casos (o respuestas distintas) que estos necesitan demasiada memoria: solo si se fuerza
com_tope <- 5000

comunidades_pedidas <- function(spec) intersect(as.character(unlist(spec$comunidades)), comunidad_metodos)

com_nombre <- function(m) t_(names(comunidad_metodos)[match(m, comunidad_metodos)])

# Argumentos de addCommunities, comunes a la pantalla y al «Código R». `args` son los de surScat (scat_args)
com_args <- function(d, spec, args) {
  vars <- as.character(spec$vars)
  if (length(vars) < 3) stop(t_("Para buscar comunidades hacen falta al menos tres variables activas."))
  dd <- args$data
  completos <- stats::complete.cases(dd)
  casos <- min(sum(completos), args$maxN %||% 2000)                    # los que se dibujan
  perfiles <- min(nrow(unique(as.data.frame(dd)[completos, vars, drop = FALSE])), casos)
  medida <- if (isTRUE(spec$com_medida %in% com_medidas)) spec$com_medida else "cosine"
  vecinos <- identical(spec$com_enlace, "k") || medida == "euclidean"  # una distancia no admite umbral
  if ((if (vecinos) perfiles else casos) > com_tope && !isTRUE(spec$force_clusters))
    stop(t_("Con más de %s casos las comunidades necesitan mucha memoria: baja el «Máximo de puntos» o marca que se calculen igualmente.", com_tope))
  num <- function(x) { v <- suppressWarnings(as.numeric(x %||% NA)); if (length(v) == 1 && !is.na(v)) v }
  out <- list(variables = vars)
  if (medida != "cosine") out$method <- medida
  if (vecinos) {
    k <- num(spec$com_k)
    # sin indicar: una décima parte de las respuestas distintas, como aconseja netCoin
    out$k <- if (!is.null(k) && k >= 1) round(k) else max(2, round(perfiles / 10))
  } else if (!is.null(num(spec$com_min))) {
    out$minL <- min(max(num(spec$com_min), 0), 1)
  }
  nominales <- vars[vapply(vars, function(v) {
    x <- d[[v]]
    is.character(x) || is.logical(x) || (is.factor(x) && !is.ordered(x))
  }, logical(1))]
  if (length(nominales)) out$nominal <- nominales
  out
}

# Por qué no ha salido un algoritmo (los avisos de netCoin vienen en inglés)
com_motivo <- function(msg) {
  m <- regmatches(msg, regexec("network of ([0-9]+) nodes; it bears ([0-9]+)", msg))[[1]]
  if (length(m)) return(t_("la red tiene %s nodos y este algoritmo admite %s: elige otro o baja el «Máximo de puntos».", m[2], m[3]))
  if (grepl("every community holds fewer than", msg)) return(t_("todas las comunidades son demasiado pequeñas: baja el parecido mínimo o sube el número de vecinos."))
  if (grepl("different profiles of answers", msg)) return(t_("hacen falta al menos tres combinaciones de respuestas distintas."))
  if (grepl("take a single value", msg)) return(t_("alguna variable activa toma un solo valor entre los casos dibujados."))
  error_es(msg)
}

# Añade a la nube una columna por algoritmo. Los que no salen no estropean la nube: el motivo queda en
# attr(net, "comunidadesFallos")
scat_comunidades <- function(net, d, spec, args) {
  pedidas <- comunidades_pedidas(spec)
  if (!length(pedidas)) return(net)
  comunes <- tryCatch({
    if (identical(spec$overlap, "patterns") && !is.null(attr(net, "sampledNodes")))
      stop(t_("Con los casos iguales juntos y una muestra dibujada no se pueden calcular comunidades: sube el «Máximo de puntos»."))
    com_args(d, spec, args)
  }, error = function(e) e)
  if (inherits(comunes, "error")) {
    attr(net, "comunidadesFallos") <- conditionMessage(comunes)
    return(net)
  }
  fallos <- character()
  for (m in pedidas) {
    res <- tryCatch(suppressWarnings(suppressMessages(
      do.call(netCoin::addCommunities, c(list(net, args$data), comunes, list(community = m))))), error = function(e) e)
    if (inherits(res, "error")) fallos <- c(fallos, paste0(com_nombre(m), ": ", com_motivo(conditionMessage(res))))
    else if (!length(columnas_de_metodo(names(res$nodes), m)))
      fallos <- c(fallos, paste0(com_nombre(m), ": ", t_("salen más de 25 grupos: sube el número de vecinos o cambia el parecido mínimo.")))
    else net <- res
  }
  if (length(fallos)) attr(net, "comunidadesFallos") <- fallos
  net
}
