# Calcula estimaciones de proporciones para diseños complejos

Procesa uno o más \`tbl_svy\` para calcular proporciones.

## Usage

``` r
obs_prop(
  designs,
  sufijo = NULL,
  var,
  des = NULL,
  multi_des = TRUE,
  es_var_estudio = FALSE,
  usar_etiqueta_var = TRUE,
  sig = FALSE,
  filt = NULL,
  rm_na_var = TRUE,
  rm_na_des = FALSE,
  parallel = FALSE,
  n_cores = NULL,
  save_xlsx = TRUE,
  dir = NULL,
  formato = TRUE,
  porcentaje = TRUE,
  decimales = 2,
  nombre = NULL,
  fuente = NULL,
  snac = FALSE,
  mostrar_pct_fiable = FALSE,
  color_fiabilidad = FALSE,
  universo_crit = FALSE,
  categoria = NULL,
  cv_umbral_alto = 0.3,
  cv_umbral_medio = 0.2,
  n_minimo = 30L,
  nivel_confianza = 0.95,
  verbose = TRUE,
  filename = NULL,
  notas = NULL,
  mostrar_evaluacion_general = TRUE,
  color_significancia = FALSE
)
```

## Arguments

- designs:

  Un objeto \`tbl_svy\` o una lista de ellos.

- sufijo:

  Vector de strings no vacíos y únicos para sufijos (p.ej. \`c("2020",
  "2022")\`).

- var:

  Un string con el nombre de la variable de interés (numérica).

- des:

  Un vector de strings con los nombres de las variables de
  desagregación.

- multi_des:

  Booleano. Si \`TRUE\` (por defecto), calcula todas las combinaciones
  de \`des\`. Si \`FALSE\`, solo calcula las desagregaciones simples.

- es_var_estudio:

  Booleano. Si \`TRUE\`, aplica criterios de fiabilidad menos estrictos
  para el tamaño muestral. Por defecto es \`FALSE\`.

- usar_etiqueta_var:

  Booleano. Si \`TRUE\` (por defecto), usa la etiqueta de la variable
  \`var\` como título en los reportes de Excel. Si es \`FALSE\` o la
  variable no tiene etiqueta, usa el nombre de la variable.

- sig:

  Booleano. Calcula pruebas consultables con \[obs_tests()\],
  independientemente de \`save_xlsx\` y \`formato\`. Entre diseños se
  supone independencia. Los contrastes de cuantiles dentro del mismo
  diseño devuelven NA con advertencia. Por defecto es \`FALSE\`.

- filt:

  Expresión de filtro. Acepta tanto una expresión R sin comillas (\`filt
  = edad \> 18\`) como un string (\`filt = "edad \> 18"\`). Ambas formas
  son equivalentes y retrocompatibles.

- rm_na_var:

  Booleano. En proporciones, \`FALSE\` incluye NA como categoría. Las
  estimaciones numéricas usan siempre casos completos de las variables
  analizadas, tanto para estimaciones como para conteos y fiabilidad.

- rm_na_des:

  Booleano. Si \`TRUE\`, excluye las observaciones con \`NA\` en las
  variables de desagregación correspondientes a cada tabla solicitada.

- parallel:

  Booleano. Activa el cálculo en paralelo. Con un único diseño y
  múltiples desagregaciones distribuye las combinaciones entre workers;
  con múltiples diseños distribuye los diseños. Por defecto \`FALSE\`.

- n_cores:

  Entero. Número de workers a usar. Si es \`NULL\`, se usa un valor
  seguro (máximo 4).

- save_xlsx:

  Booleano. Si \`TRUE\`, guarda un reporte en Excel.

- dir:

  Un string con la ruta del directorio donde se guardará el archivo
  Excel. Obligatorio cuando \`save_xlsx = TRUE\` (no tiene valor por
  defecto, para no escribir en el directorio de trabajo sin
  consentimiento explícito). Use por ejemplo \`dir = tempdir()\` o una
  ruta de su proyecto. Se crea si no existe.

- formato:

  Booleano. Si \`TRUE\`, genera un reporte de Excel con formato
  avanzado.

- porcentaje:

  Booleano. Si \`TRUE\`, las estimaciones y errores estándar se
  multiplican por 100.

- decimales:

  Entero. Número de decimales para las estimaciones en Excel.

- nombre:

  String. Nombre del indicador que se muestra en el reporte Excel. Si se
  especifica, sobrescribe la etiqueta de variable aunque
  \`usar_etiqueta_var = TRUE\`.

- fuente:

  String. Fuente de los datos para el pie del reporte Excel. Acepta
  claves estándar (\`"casen"\`, \`"ebs"\`, \`"endide"\`, \`"eanna"\`,
  \`"elpi"\`) o texto libre.

- snac:

  Booleano. Si \`TRUE\`, omite la hoja de formato del nivel nacional. El
  consolidado siempre incluye el nivel nacional. Por defecto \`FALSE\`.

- mostrar_pct_fiable:

  Booleano. Si \`TRUE\`, la nota de fiabilidad incluye el porcentaje de
  estimaciones fiables del cuadro. Por defecto \`FALSE\`.

- color_fiabilidad:

  Booleano. Si \`TRUE\`, colorea el texto de las celdas de estimación
  según su fiabilidad: ámbar para poco fiable, rojo para no fiable. Por
  defecto \`FALSE\`.

- universo_crit:

  Booleano. Solo aplica a \`obs_prop\`. Si \`TRUE\`, fuerza el uso del N
  total del dominio (suma de categorías) para el criterio muestral de
  fiabilidad, independientemente del número de categorías. Por defecto
  \`FALSE\` (comportamiento automático).

- categoria:

  Vector de etiquetas o códigos originales para filtrar las categorías
  de \`var\` que se muestran en el resultado y el reporte Excel. Los
  códigos pueden ser no consecutivos, como en variables
  \`haven_labelled\`.

- cv_umbral_alto:

  Numérico. Umbral de CV para clasificar una estimación como "No Fiable
  (CV)". Por defecto \`0.30\`.

- cv_umbral_medio:

  Numérico. Umbral de CV para clasificar una estimación como "Poco
  Fiable (CV)". Por defecto \`0.20\`.

- n_minimo:

  Entero. Tamaño muestral mínimo para el criterio de fiabilidad. Por
  defecto \`30\`.

- nivel_confianza:

  Numérico. Nivel de confianza para intervalos y pruebas de
  significancia. Por defecto \`0.95\`.

- verbose:

  Booleano. Si \`TRUE\` (por defecto), muestra mensajes de progreso.

- filename:

  Nombre personalizado del archivo Excel, con o sin extensión \`.xlsx\`.
  Si es \`NULL\`, se genera automáticamente; los nombres automáticos
  solo se truncan cuando exceden el límite portable y conservan años y
  tipo.

- notas:

  Vector de textos para notas al pie personalizadas. Se rotulan
  automáticamente con letras y se escriben antes de la fuente.

- mostrar_evaluacion_general:

  Booleano. Si \`TRUE\` (por defecto), incluye la evaluación general de
  fiabilidad dentro de las notas del tabulado.

- color_significancia:

  Booleano. Si \`TRUE\`, destaca los p-valores menores que \`1 -
  nivel_confianza\` en las tablas de significancia. Por defecto
  \`FALSE\`.

## Value

Un data.frame con los resultados consolidados (invisiblemente). Conserva
las pruebas y tablas del reporte en atributos; use \[obs_tests()\] para
consultar las pruebas y \[obs_export()\] para exportar sin recalcular.

## Examples

``` r
library(srvyr)
library(dplyr)
# Se usa una región pequeña (Aysén) para un ejemplo rápido;
# con la base completa el uso es idéntico.
design_2022 <- casen_2022 %>%
  filter(region == 11) %>%
  as_survey_design(ids = varunit, strata = varstrat,
                   weights = expr, nest = TRUE)
obs_prop(design_2022, sufijo = "2022", var = "pobreza",
         porcentaje = TRUE, save_xlsx = FALSE, verbose = FALSE)
```
