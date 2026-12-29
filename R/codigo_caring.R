# «Código R» en su versión corta: con las funciones de caring2 (la versión nativa está en codigo_r.R)

# Script que rehace con caring2 la tabla (`que = "tabla"`) o el gráfico (`que = "grafico"`) de la receta `sp`
codigo_caring <- function(d, sp, que = c("tabla", "grafico")) {
  que <- match.arg(que)
  literal <- function(x) paste(deparse(x, width.cutoff = 100), collapse = "\n  ")
  receta <- compact(sp)
  # los conjuntos que se usan: el script de preparación deja sus tablas aparte, y la función los busca en `datos`
  usados <- grep("^mr:", unlist(sp[c("v1", "v2", "v3", "filas", "columnas", "vars", "cols")]), value = TRUE)
  conjuntos <- mrsets(d)[unique(sub("^mr:", "", usados))]
  # lo que la aplicación toma de la sesión y no va en la receta
  opciones <- compact(list(
    caring.nombres = sp$nombres,
    caring.palette = if (!identical(getOption("caring.palette", "netcoin"), "netcoin")) getOption("caring.palette"),
    caring2.idioma = if (!identical(idioma(), "es")) idioma()))
  paste(c(
    paste0("# ", if (que == "tabla") "Tabla" else "Gráfico", " generado con caring2"),
    "# Ejecuta antes el script de preparación de datos, que deja `datos`.",
    "", "library(caring2)",
    if (length(opciones)) paste0("options(", paste(names(opciones), vapply(opciones, literal, ""), sep = " = ", collapse = ", "), ")"),
    if (length(conjuntos)) paste0("attr(datos, \"mrsets\") <- ", literal(conjuntos)),
    "",
    paste0("receta <- ", literal(receta)),
    "resultado <- caring2:::explore_from_spec(datos, receta)",
    if (que == "tabla") "resultado$table" else "resultado$plot"), collapse = "\n")
}
