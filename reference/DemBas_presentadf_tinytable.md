# Presenta un data.frame como tabla con tinytable (HTML, Typst o LaTeX)

Equivalente a
[`DemBas_presentadf`](https://DemographyBasic.github.io/reference/DemBas_presentadf.md)
pero con el paquete tinytable (en Suggests) en vez de knitr +
kableExtra. La ventaja: el mismo objeto se renderiza bien en HTML, en
PDF vía Typst y en PDF vía LaTeX, eligiendo el formato automáticamente
según el chunk de Quarto/R Markdown donde se imprima. kableExtra no
tiene salida Typst (cae a una tabla markdown sin estilo).

## Usage

``` r
DemBas_presentadf_tinytable(
  datos1,
  scaption = NULL,
  tfuente = NULL,
  alineacion = NULL,
  rayado = TRUE
)
```

## Arguments

- datos1:

  data.frame o tibble con los datos a presentar.

- scaption:

  Cadena de texto opcional con el título (caption) de la tabla. Por
  defecto NULL.

- tfuente:

  Tamaño de fuente en puntos (p. ej. 8, 10, 12), como en
  [`DemBas_presentadf`](https://DemographyBasic.github.io/reference/DemBas_presentadf.md).
  Se convierte internamente a \`em\` (puntos/12), que es la unidad que
  usa tinytable en HTML y Typst. Si es NULL, el de defecto de tinytable.

- alineacion:

  Cadena de alineación por columna para tinytable (p. ej. \`"lcr"\`:
  izquierda, centro, derecha; una letra por columna). Si es NULL,
  tinytable alinea texto a la izquierda y números a la derecha.

- rayado:

  Valor lógico. Si TRUE, aplica el tema rayado (\`theme_striped()\`).
  Por defecto TRUE.

## Value

Objeto \`tinytable\` listo para imprimir en el chunk (HTML, Typst o
LaTeX según el formato del documento) o guardar con
\`tinytable::save_tt()\`.

## Details

Uso típico en un \`.qmd\`: basta el chunk con la llamada, tinytable
detecta el formato de salida:


    ```{r}
    DemBas_presentadf_tinytable(datos, scaption = "Mi tabla")
    ```

## Examples

``` r
if (requireNamespace("tinytable", quietly = TRUE)) {
  DemBas_presentadf_tinytable(mtcars[1:3, 1:3],
                              scaption = "Primeras filas de mtcars")
}

    
      // The table is complete without scripts. Only adapt rules to live theme changes.
      if (window.TinyTableRules) {
        window.TinyTableRules.tables.add("tinytable_9fkge7fykdbxkd94hsbw");
        window.addEventListener("load", window.TinyTableRules.watch, { once: true });
      }
    

    #tinytable_9fkge7fykdbxkd94hsbw td.tinytable_css_1, #tinytable_9fkge7fykdbxkd94hsbw th.tinytable_css_1 {  position: relative; --border-bottom: 1; --border-left: 0; --border-right: 0; --border-top: 0; --line-color-bottom: var(--tt-line-color); --line-color-left: var(--tt-line-color); --line-color-right: var(--tt-line-color); --line-color-top: var(--tt-line-color); --line-width-bottom: 0.08em; --line-width-left: 0.1em; --line-width-right: 0.1em; --line-width-top: 0.1em; --line-type-bottom: solid; --line-type-left: solid; --line-type-right: solid; --line-type-top: solid; --trim-bottom-left: 0%; --trim-bottom-right: 0%; --trim-left-bottom: 0%; --trim-left-top: 0%; --trim-right-bottom: 0%; --trim-right-top: 0%; --trim-top-left: 0%; --trim-top-right: 0%; ; background-color: var(--tt-striped-bg, rgba(128, 128, 128, .14)) }
    #tinytable_9fkge7fykdbxkd94hsbw td.tt-s2, #tinytable_9fkge7fykdbxkd94hsbw th.tt-s2 { position: relative; background-color: var(--tt-striped-bg, rgba(128, 128, 128, .14)) }
    #tinytable_9fkge7fykdbxkd94hsbw td.tinytable_css_3, #tinytable_9fkge7fykdbxkd94hsbw th.tinytable_css_3 {  position: relative; --border-bottom: 1; --border-left: 0; --border-right: 0; --border-top: 1; --line-color-bottom: var(--tt-line-color); --line-color-left: var(--tt-line-color); --line-color-right: var(--tt-line-color); --line-color-top: var(--tt-line-color); --line-width-bottom: 0.05em; --line-width-left: 0.1em; --line-width-right: 0.1em; --line-width-top: 0.08em; --line-type-bottom: solid; --line-type-left: solid; --line-type-right: solid; --line-type-top: solid; --trim-bottom-left: 0%; --trim-bottom-right: 0%; --trim-left-bottom: 0%; --trim-left-top: 0%; --trim-right-bottom: 0%; --trim-right-top: 0%; --trim-top-left: 0%; --trim-top-right: 0%; ; font-weight: bold; background-color: #E5E5E5; --tt-line-color: var(--tt-print-line, black) }
    

      
Primeras filas de mtcars
        
mpg
```
