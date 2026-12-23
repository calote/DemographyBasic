# Presenta un data.frame como tabla con tinytable (modelo 01)

Versión de
[`DemBas_presentadf_tinytable`](https://DemographyBasic.github.io/reference/DemBas_presentadf_tinytable.md)
con los parámetros de
[`DemBas_presentadf_modelo01`](https://DemographyBasic.github.io/reference/DemBas_presentadf_modelo01.md)
(nombres de columnas, alineación por columna y tamaño de fuente), pero
generando la tabla con tinytable en vez de kableExtra, para poder usarla
también en documentos Quarto con salida Typst.

## Usage

``` r
DemBas_presentadf_modelo01_tinytable(
  df_tabla,
  tfuente = 8,
  leyendatabla = NULL,
  vCabecera = NULL,
  valigncol = NULL,
  rayado = TRUE
)
```

## Arguments

- df_tabla:

  data.frame o tibble con los datos a presentar.

- tfuente:

  Tamaño de fuente para la tabla. Por defecto 8 (sin efecto si se pasa
  NULL).

- leyendatabla:

  Cadena de texto opcional con el título (caption) de la tabla. Por
  defecto NULL.

- vCabecera:

  Vector de caracteres opcional con los nombres de columnas a usar en
  lugar de los originales. Debe tener la misma longitud que el número de
  columnas. Por defecto NULL.

- valigncol:

  Cadena de alineación por columna (p. ej. \`"clclc"\` en la versión
  kableExtra; en tinytable se usan las letras \`l\`, \`c\`, \`r\`:
  \`"lclcc"\`). Si es NULL, alineación por defecto de tinytable.

- rayado:

  Valor lógico. Si TRUE, aplica el tema rayado. Por defecto TRUE.

## Value

Objeto \`tinytable\` (HTML, Typst o LaTeX según el documento).

## Examples

``` r
if (requireNamespace("tinytable", quietly = TRUE)) {
  DemBas_presentadf_modelo01_tinytable(
    mtcars[1:3, 1:3], leyendatabla = "Ejemplo",
    vCabecera = c("Marca", "Millas/gal", "Cilindros"))
}

    
      // The table is complete without scripts. Only adapt rules to live theme changes.
      if (window.TinyTableRules) {
        window.TinyTableRules.tables.add("tinytable_wj2fqcylfuajg5lpaf7k");
        window.addEventListener("load", window.TinyTableRules.watch, { once: true });
      }
    

    #tinytable_wj2fqcylfuajg5lpaf7k td.tinytable_css_1, #tinytable_wj2fqcylfuajg5lpaf7k th.tinytable_css_1 {  position: relative; --border-bottom: 1; --border-left: 0; --border-right: 0; --border-top: 0; --line-color-bottom: var(--tt-line-color); --line-color-left: var(--tt-line-color); --line-color-right: var(--tt-line-color); --line-color-top: var(--tt-line-color); --line-width-bottom: 0.08em; --line-width-left: 0.1em; --line-width-right: 0.1em; --line-width-top: 0.1em; --line-type-bottom: solid; --line-type-left: solid; --line-type-right: solid; --line-type-top: solid; --trim-bottom-left: 0%; --trim-bottom-right: 0%; --trim-left-bottom: 0%; --trim-left-top: 0%; --trim-right-bottom: 0%; --trim-right-top: 0%; --trim-top-left: 0%; --trim-top-right: 0%; ; font-size: 0.666666666666667em; background-color: var(--tt-striped-bg, rgba(128, 128, 128, .14)) }
    #tinytable_wj2fqcylfuajg5lpaf7k td.tt-s2, #tinytable_wj2fqcylfuajg5lpaf7k th.tt-s2 { position: relative; font-size: 0.666666666666667em }
    #tinytable_wj2fqcylfuajg5lpaf7k td.tt-s3, #tinytable_wj2fqcylfuajg5lpaf7k th.tt-s3 { position: relative; font-size: 0.666666666666667em; background-color: var(--tt-striped-bg, rgba(128, 128, 128, .14)) }
    #tinytable_wj2fqcylfuajg5lpaf7k td.tinytable_css_4, #tinytable_wj2fqcylfuajg5lpaf7k th.tinytable_css_4 {  position: relative; --border-bottom: 1; --border-left: 0; --border-right: 0; --border-top: 1; --line-color-bottom: var(--tt-line-color); --line-color-left: var(--tt-line-color); --line-color-right: var(--tt-line-color); --line-color-top: var(--tt-line-color); --line-width-bottom: 0.05em; --line-width-left: 0.1em; --line-width-right: 0.1em; --line-width-top: 0.08em; --line-type-bottom: solid; --line-type-left: solid; --line-type-right: solid; --line-type-top: solid; --trim-bottom-left: 0%; --trim-bottom-right: 0%; --trim-left-bottom: 0%; --trim-left-top: 0%; --trim-right-bottom: 0%; --trim-right-top: 0%; --trim-top-left: 0%; --trim-top-right: 0%; ; font-weight: bold; font-size: 0.666666666666667em; background-color: #E5E5E5; --tt-line-color: var(--tt-print-line, black) }
    

      
Ejemplo
        
Marca
```
