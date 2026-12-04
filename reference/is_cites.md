# Verificación Booleana de Inclusión en los Apéndices CITES del Perú

Comprueba de forma vectorizada si cada uno de los nombres científicos
consultados se encuentra incluido en los Apéndices CITES del Perú como
taxón aceptado o sinónimo oficial sin calificadores de incertidumbre.
Las coincidencias por género, sufijo o aproximación deben revisarse con
[`cites_match()`](https://paulesantos.github.io/citesperu/reference/cites_match.md)
y no devuelven `TRUE` en esta función.

## Usage

``` r
is_cites(
  splist,
  taxon = c("all", "fauna", "flora"),
  edition = c("latest", "all", "2026", "2023", "2019", "2018"),
  allow_synonyms = TRUE
)

is_cites_pe(
  splist,
  taxon = c("all", "fauna", "flora"),
  edition = c("latest", "all", "2026", "2023", "2019", "2018"),
  allow_synonyms = TRUE
)

cites_is_cites(
  splist,
  taxon = c("all", "fauna", "flora"),
  edition = c("latest", "all", "2026", "2023", "2019", "2018"),
  allow_synonyms = TRUE
)
```

## Arguments

- splist:

  Vector de caracteres con nombres científicos, o un `data.frame` con
  una columna de nombres taxonómicos.

- taxon:

  Subconjunto de evaluación: `"all"` (fauna y flora, por defecto),
  `"fauna"` o `"flora"`.

- edition:

  Edición del listado: `"latest"` (fauna 2026 y flora 2018), `"all"`,
  `"2026"`, `"2023"`, `"2019"` o `"2018"`. Las ediciones 2019, 2023 y
  2026 contienen solo fauna. Véase
  [`cites_match()`](https://paulesantos.github.io/citesperu/reference/cites_match.md)
  para la prioridad entre ediciones.

- allow_synonyms:

  Si es `TRUE` (por defecto), considera válidos los sinónimos oficiales
  registrados en los documentos del MINAM.

## Value

Un vector lógico (`TRUE`, `FALSE` o `NA`) con la misma longitud que el
vector de nombres (o tantas posiciones como filas de la tabla). `NA`
indica una entrada ausente, vacía o compuesta solo de espacios. `FALSE`
incluye nombres no encontrados y coincidencias que requieren validación;
no implica ausencia de protección legal.

## Examples

``` r
# Entradas inciertas y ausentes
is_cites(c("Astur bicolor", "Touit sp.", "Tremarctos ornatu", NA, ""),
         edition = "2026")
#> [1]  TRUE FALSE FALSE    NA    NA

# Consulta vectorizada simple
is_cites(c(
  "Tremarctos ornatus",
  "Swietenia macrophylla",
  "Canis lupus familiaris",
  "Homo sapiens"
))
#> [1]  TRUE  TRUE FALSE FALSE

# Consulta diferenciando fauna y flora
is_cites("Tremarctos ornatus", taxon = "fauna")
#> [1] TRUE
is_cites("Tremarctos ornatus", taxon = "flora")
#> [1] FALSE
```
