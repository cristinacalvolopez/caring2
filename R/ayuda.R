# Ayuda guiada --------------------------------------------------------------------------------------
# «¿Cómo se lee?» de cada análisis (Explorar y Analizar) y visita guiada de la aplicación.

ayuda_detalle <- function(titulo = "¿Cómo se lee?", ...) {
  tags$details(class = "c-howto", tags$summary(t_(titulo)), div(class = "c-howto-body", ...))
}

# Redes -------------------------------------------------------------------------------------------
# Una explicación breve y directa de cada análisis (sin desplegables ni listas).
net_help <- list(
  factorial = "Cada punto es un caso: los que responden de forma parecida quedan cerca. Los colores son grupos de casos parecidos.",
  coincidencias = "Cada nodo es una categoría y su tamaño indica cuántos casos la tienen. Una línea une dos categorías que aparecen juntas más de lo esperado por azar.",
  correlaciones = "Cada nodo es una variable. Una línea une dos variables correlacionadas; cuanto más gruesa, más fuerte es la relación.",
  loglineal = "Cada nodo es una categoría. Una línea une dos categorías asociadas entre sí, teniendo en cuenta el resto de variables del modelo.",
  arbol = "La caja de arriba son todos los casos. Cada rama los divide según la variable que mejor separa los valores de la que quieres explicar, y así hasta que no hay diferencias significativas.",
  regresion = "Los nodos son la variable que quieres explicar y sus variables explicativas. Una línea indica un efecto significativo; al pulsarla ves su tamaño y su signo.",
  multiple = "Cada nodo es una opción y su tamaño indica cuántas personas la marcan. Una línea une dos opciones que se marcan juntas más de lo esperado.",
  evolucion = "Cada barra es un caso, desde su inicio hasta su fin. Las barras que se solapan coinciden en el tiempo.",
  trayectorias = "Las flechas van de las causas a los efectos y su número indica la fuerza del efecto, entre −1 y 1. En naranja, los efectos positivos; en azul, los negativos."
)

net_help_ui <- function(type) {
  h <- net_help[[type]]
  if (is.null(h)) return(NULL)
  p(class = "c-net-help", t_(h))
}

# Visita guiada ---------------------------------------------------------------------------------------
# Cada paso: selector CSS del elemento que se resalta, título y texto. Los pasos cuyo elemento no
# está en pantalla se saltan.
tour_steps <- function(where = "proyecto") {
  paso <- function(sel, titulo, texto) list(sel = sel, title = titulo, text = texto)
  if (identical(where, "inicio")) {
    return(list(
      paso(".c-new", t_("Nuevo proyecto"), t_("Sube tu base de datos (SPSS, Stata, R, CSV, Excel…) o usa los datos de ejemplo. Cada proyecto guarda sus datos, cambios, resultados e informes.")),
      paso("#projects-filter", t_("Tus proyectos"), t_("Filtra los tuyos, los que te han compartido y la papelera, donde lo borrado se guarda 30 días.")),
      paso("#projects-search", t_("Buscar"), t_("Escribe parte del nombre del proyecto o del archivo.")),
      paso("#nav_help", t_("Ayuda"), t_("Aquí tienes la explicación de cada paso y puedes volver a ver esta visita."))))
  }
  if (identical(where, "variables")) return(tour_vars_steps(paso, novedad = TRUE))
  list(
    paso(".c-steps", t_("Cuatro pasos"), t_("Datos → Tablas → Análisis → Informes. Al pulsar cada uno salen sus opciones. Puedes ir y volver cuando quieras: todo se guarda solo.")),
    paso("#project-datos-vars", t_("Tus variables"), t_("Pulsa una variable para cambiar su nombre, su etiqueta o sus categorías, recodificarla, marcar perdidos o cambiar su tipo.")),
    tour_vars_steps(paso)[[1]],
    tour_vars_steps(paso)[[2]],
    paso("#project-datos-tools", t_("Herramientas"), t_("Renombrar muchas variables con una expresión regular, ordenarlas, cambiar el tipo o recodificar varias a la vez, invertir escalas, crear índices (con alfa de Cronbach), unir otro archivo y descargar el libro de códigos.")),
    paso("#project-datos-view", t_("Revisar los datos"), t_("En «Revisar» caring2 busca casos repetidos, variables vacías o códigos como 99 que en realidad son «No sabe».")),
    paso(".c-history", t_("Historial"), t_("Cada cambio queda aquí y se puede quitar. El archivo original nunca se modifica.")),
    paso(".c-steps [data-step='explorar']", t_("Tablas"), t_("Elige una, dos o tres dimensiones: caring2 propone el gráfico, la tabla y la prueba estadística. Si eliges varias a la vez, salen juntas en una tabla. Con «+ Añadir al informe» guardas el resultado.")),
    paso(".c-steps [data-step='redes']", t_("Análisis"), t_("Coincidencias, correlaciones, nube de puntos, evolución temporal, ecuaciones estructurales… calculadas con netCoin.")),
    paso(".c-steps [data-step='informes']", t_("Informes"), t_("Monta diapositivas o un informe con tus resultados y descárgalo en PowerPoint, Word, PDF o HTML, o compártelo con un enlace.")),
    paso("#project-code", t_("Código R"), t_("El script de R que reproduce todos los cambios que has hecho en los datos.")))
}

# Pasos sobre la organización de las variables. Van dentro de la visita del proyecto y,
# para quien ya la había hecho, como una visita corta de novedades (where = "variables").
tour_vars_steps <- function(paso, novedad = FALSE) {
  pasos <- list(
    paso("#project-datos-vars .rt-td-select", if (novedad) t_("Novedad: elegir varias variables") else t_("Elegir varias variables"),
         t_("Marca las casillas para elegir varias. Aparece una barra para ver solo esas, añadirlas a un grupo, ocultarlas o eliminarlas. Y las traen ya puestas «+ Conjunto de respuesta múltiple» y las Herramientas: renombrar, ordenar, cambiar el tipo, recodificar…")),
    paso(".c-vgroups-card", t_("Grupos de variables"),
         t_("Reúne las variables que van juntas (una puede estar en varios grupos). Filtra con ellos esta lista y, en Tablas, Análisis y las herramientas, añade un grupo entero de una vez. Las variables ocultas siguen en los datos, pero no aparecen en los análisis.")))
  if (novedad) pasos <- c(pasos, list(
    paso("#project-datos-tools", t_("Renombrar y ordenar"),
         t_("En Herramientas puedes renombrar muchas variables con una expresión regular y ordenarlas arrastrándolas o con un orden rápido. Todo queda en el historial y en el script de R."))))
  pasos
}
