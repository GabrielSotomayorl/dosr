# Exportar un resultado sin recalcular

Exportar un resultado sin recalcular

## Usage

``` r
obs_export(x, dir, filename = NULL, formato = TRUE, verbose = TRUE)
```

## Arguments

- x:

  Resultado de una función \`obs\_\*\`. Con \`formato = FALSE\` se
  admite una tabla filtrada que conserve los atributos del resultado.

- dir:

  Directorio de salida.

- filename:

  Nombre del archivo; por defecto usa el nombre automático.

- formato:

  Si \`TRUE\`, incluye las tablas de formato y las pruebas.

- verbose:

  Mostrar la ruta del archivo generado.

## Value

Ruta del archivo generado (invisiblemente). Sobrescribe el archivo si ya
existe. El resultado puede guardarse con \`saveRDS()\` y exportarse
después de recuperarlo con \`readRDS()\`, sin conservar el diseño
original.
