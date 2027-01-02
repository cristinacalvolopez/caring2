# *caring2* · Coincidencias en encuestas

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24840373.svg)](https://doi.org/10.5281/zenodo.24840373)

*caring2* es una aplicación web para analizar encuestas sin programar. Subes una base
de datos tal como esté, la preparas, la exploras con tablas y la conviertes en **redes de
coincidencias**: gráficos interactivos que muestran qué respuestas tienden a darse juntas
en las mismas personas. Al final, montas con los resultados unas diapositivas o un informe.

**Úsala en línea:** [caring.usal.es/caring2](https://caring.usal.es/caring2/). Es la
versión publicada en el servidor de la Universidad de Salamanca y puede no ser la última
de este repositorio.

## ¿Qué es una red de coincidencias?

Cada nodo es una categoría de respuesta, por ejemplo «Mujer», «Universitarios» o «Lee
prensa», y su tamaño indica cuántas personas la tienen. Dos nodos se unen cuando esas
categorías coinciden en las mismas personas más de lo que cabría esperar por azar, según
una prueba estadística. Así se ven de un vistazo perfiles y asociaciones que en tablas
cruzadas exigirían muchas comparaciones.

## Para quién es

Para investigadores, docentes y estudiantes de ciencias sociales, y para cualquiera que
trabaje con encuestas (del CIS o propias) y quiera pasar de los datos en bruto a
resultados presentables sin escribir código. Quien sí programa puede descargar, en cada
paso, el script de R que reproduce lo hecho.

## Qué se puede hacer

Todo ocurre dentro de un proyecto, en cuatro pasos:

1. **Datos.** Subir una base de datos tal como esté (SPSS, Stata, CSV, Excel o SAS; en
   local, también R) y renombrar, recodificar, marcar perdidos, cambiar tipos, crear
   variables con fórmulas, filtrar casos y definir conjuntos de respuesta múltiple
   (*caring2* sugiere los que detecta). Con los estudios del CIS, armoniza las variables
   sociodemográficas y recodifica las de voto por familias políticas. El archivo original nunca se modifica: cada cambio queda en un
   historial que se puede deshacer y exportar como script de R.
2. **Tablas.** Tablas, gráficos y pruebas estadísticas de una a tres variables (con
   variable de control), con varias variables a la vez en filas y columnas y ponderación
   opcional. Se exportan a CSV y Excel.
3. **Análisis.** Redes de coincidencias, correlaciones, mapas factoriales y nube de
   puntos, modelos log-lineales, regresión, incidencias, evolución temporal y
   trayectorias (ecuaciones estructurales), todo con
   [netCoin](https://CRAN.R-project.org/package=netCoin).
4. **Informes.** Diapositivas o informes con los resultados, en lienzo libre o por
   bloques, exportables a PowerPoint, Word, PDF o HTML (con las redes interactivas).

Tiene cuentas de usuario (correo y contraseña), un modo invitado sin registro,
proyectos compartidos (lector o editor) y un panel de administración.

*caring2* rehace desde cero [caring](https://caring.usal.es), la aplicación original
del proyecto netCoin, para que sea más fácil para quien empieza y no exija datos limpios.

## Probarlo en tu ordenador

Necesitas **R ≥ 4.1** y, para exportar a PDF y poner las redes como imagen en
PowerPoint y Word, **Google Chrome** o Chromium.

Descarga el código con `git clone` o con el botón **Code → Download ZIP** de esta
página (y descomprímelo). Después, en una terminal:

```bash
git clone https://github.com/cristinacalvolopez/caring2.git
cd caring2
Rscript instalar.R          # instala los paquetes que falten (solo la primera vez)
Rscript -e 'shiny::runApp(launch.browser = TRUE)'
```

O, desde la consola de R (RStudio, VS Code…), sitúate en la carpeta descargada y
ejecuta `iniciar.R`, que instala lo que falte y abre la aplicación en el navegador:

```r
setwd("ruta/donde/esta/caring2")   # la carpeta que has descargado
source("iniciar.R")
```

Si prefieres instalarlo como paquete, después basta una instrucción desde cualquier carpeta:

```r
remotes::install_github("cristinacalvolopez/caring2")   # solo la primera vez
caring2::iniciar()
```

Se abre el navegador con la página de acceso. Para probar sin registrarte, pulsa
**Probar sin cuenta** y después **Usar los datos de demostración**.

En tu ordenador se admiten también archivos de R (.rds, .RData). En un servidor no,
por seguridad: abrirlos puede ejecutar código escondido en ellos.

## Dónde se guardan los datos

Todo se guarda en la carpeta `storage/`, que no se sube a GitHub. Con `caring2::iniciar()`,
si la carpeta actual no tiene datos, `storage/` y `caring/` se crean en la carpeta de datos
del usuario (`tools::R_user_dir("caring2", "data")`):

| Qué | Dónde |
|---|---|
| Usuarios, sesiones, proyectos, permisos y ajustes | `storage/caring.sqlite` |
| Archivos de cada proyecto | `storage/users/<usuario>/projects/<proyecto>/` |
| Correos (en local no se envían) | `storage/correo/` |

Además, en tu ordenador, cada red que se crea y cada informe que se exporta en HTML
se guardan como copia en la carpeta **`caring/`** (en la raíz del programa), con la
fecha y el título en el nombre. En un servidor no se guardan, porque llevan datos de
los usuarios, salvo que se indique una carpeta con `CARING_HTML_DIR`. La carpeta se crea si no existe; nunca se borra ni se
sobrescribe ningún archivo. Tampoco se sube a GitHub.

Las contraseñas se guardan cifradas con Argon2 (nunca en claro). Los proyectos de
invitado se borran solos a las 24 horas.

### Configuración (variables de entorno)

| Variable | Para qué | Por defecto |
|---|---|---|
| `CARING_STORAGE` | carpeta de datos | `./storage` |
| `CARING_DB` | archivo de la base de datos | `<storage>/caring.sqlite` |
| `CARING_MAX_MB` | tamaño máximo por archivo (MB) hasta que se cambie en Administración | `200` |
| `CARING_SECURE` | `true` si se sirve por https | `false` |
| `CARING_BASE_URL` | dirección pública de la app (p. ej. `https://caring.usal.es/`). Con ella se escriben los enlaces de los correos (recuperar contraseña, verificar correo, invitaciones) y los enlaces públicos. **Ponla en cualquier servidor con correo**: sin ella se usa la dirección que dice el navegador, que un cliente malintencionado puede falsificar | — |
| `CARING_HTML_DIR` | carpeta donde se guarda una copia de cada red y de cada informe HTML (nunca se borra ni se sobrescribe nada) | en local, `./caring`; en un servidor, ninguna (no se guardan) |
| `CARING_MAIL` | `console` guarda los correos en archivos; `smtp` los envía | `console` |
| `CARING_SMTP_SERVER` | servidor SMTP, p. ej. `smtps://smtp.usal.es:465` | — |
| `CARING_SMTP_USER` / `CARING_SMTP_PASSWORD` | credenciales SMTP (si hacen falta) | — |
| `CARING_MAIL_FROM` | remitente de los correos | — |
| `CARING_SMTP_SSL` | `force`, `try` o `no` | `force` |
| `CARING_FORMATOS_R` | `true` para admitir archivos de R (.rds, .RData) también en un servidor; desaconsejado | — |

## Pruebas automáticas

```bash
Rscript -e 'pkgload::load_all(quiet = TRUE); testthat::test_dir("tests/testthat")'
```

Las pruebas cubren usuarios y sesiones, importación de todos los formatos y
codificaciones (UTF-8, Latin-1/Windows, BOM, `;` con coma decimal, ñ y tildes en
nombres y categorías), el historial de cambios, el análisis exploratorio, los seis
tipos de red y la exportación a PowerPoint, Word, HTML y PDF.

## Estructura

```
R/             código de la aplicación (un archivo por módulo)
inst/app/www/  estilos, tipografía Roboto, logo y JavaScript (editor de informes)
inst/app/templates/  plantilla de PowerPoint 16:9
inst/extdata/  datos de demostración
tests/         pruebas automáticas
app.R          punto de entrada (shiny::runApp)
```

## Equipo

*caring2* es parte del [proyecto netCoin](https://sociocav.usal.es/me/Galerias/)
(Análisis reticular de coincidencias) de la Universidad de Salamanca. Las redes se
calculan con el paquete [netCoin](https://CRAN.R-project.org/package=netCoin), de
Modesto Escobar, David Barrios, Carlos Prieto, Luis Martínez-Uribe, Pablo
Cabrera-Álvarez y Cristina Calvo-López.

**Contacto:** [gas@usal.es](mailto:gas@usal.es) ·
**Más sobre el proyecto:** https://sociocav.usal.es/me/Galerias/

*caring2* se desarrolla en el proyecto PID2023-147358NB-I00 «CARING-SI: Gráficos de
coincidencias y regresión para el estudio de la identidad», financiado por
MICIU/AEI/10.13039/501100011033 (Proyectos de Generación de Conocimiento 2023, 2024-2027).

El *caring* original nació en el proyecto PGC2018-093755-B-I00 «NCA: Análisis reticular
de coincidencias» (Ministerio de Ciencia e Innovación, 2019-2022) y contó también con
financiación de la Universidad de Salamanca, la Junta de Castilla y León, el Fondo Social
Europeo y el Ministerio de Economía y Empresa.

## Cómo citarlo

Calvo-López, C. y Escobar, M. (2026). *caring2: Coincidencias en Encuestas* (versión 1.0.0)
[Software]. Zenodo. https://doi.org/10.5281/zenodo.25666808

El DOI [10.5281/zenodo.24840373](https://doi.org/10.5281/zenodo.24840373) lleva siempre a
la última versión publicada. El botón «Cite this repository» de GitHub da la cita
en APA y BibTeX.

## Licencia

[CC BY-SA 4.0](https://creativecommons.org/licenses/by-sa/4.0/deed.es) (Creative Commons
Atribución-CompartirIgual 4.0 Internacional). Puedes usar, copiar, modificar y
redistribuir *caring2*, también con fines comerciales, siempre que cites a sus autores y
compartas las obras derivadas con la misma licencia. El texto completo está en
[LICENSE](LICENSE).

Incluye código de sortCIS (Modesto Escobar), que se distribuye aquí con la misma
licencia, con permiso de su autor.
