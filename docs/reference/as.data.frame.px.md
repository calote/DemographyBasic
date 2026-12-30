# Convierte un objeto px (de read_px) a data.frame

Metodo S3 vendorizado desde pxR (GPL-3, ver nota de licencia en la
cabecera de este fichero): sin el, \`as.data.frame()\` sobre el objeto
de \`read_px()\` falla fuera de pxR. La rama "wide" usa
\`reshape2::dcast\` (paquete en Suggests); el formato "long" por defecto
no lo necesita.

## Usage

``` r
# S3 method for class 'px'
as.data.frame(
  x,
  ...,
  use.codes = FALSE,
  warnings.as.errors = TRUE,
  direction = "long"
)
```

## Arguments

- x:

  Objeto \`px\` devuelto por \[DemBas_read_px()\].

- ...:

  Argumentos adicionales (no utilizados).

- use.codes:

  Lógico o vector de nombres de variables: si TRUE, sustituye los
  códigos por sus etiquetas.

- warnings.as.errors:

  Lógico: convertir avisos en errores.

- direction:

  \`"long"\` (por defecto) o \`"wide"\`.
