# Fauna del Perú incluida en los Apéndices CITES (2026)

Listado MINAM 2026 importado de la hoja `CITES` del Excel original.
Contiene 577 especies: 55 en Apéndice I, 507 en II y 15 en III. Es la
referencia de fauna utilizada por `cites_match(edition = "latest")`.

## Usage

``` r
cites_fauna_peru_2026
```

## Format

Un tibble con 577 filas y 17 variables:

- n:

  Número correlativo de la fuente, de 1 a 577.

- fauna_silvestre_especie_hidrobiologica:

  Grupo sectorial de la fuente.

- phyllum:

  Phyllum consignado en la fuente.

- clase:

  Clase taxonómica.

- orden:

  Orden taxonómico.

- familia:

  Familia taxonómica.

- genero:

  Género consignado en la fuente.

- especie_nombre_cientifico:

  Nombre científico de la edición 2026.

- nombre_comun:

  Nombres comunes, conservados como texto multivaluado.

- apendice:

  Apéndice CITES: I, II o III.

- inclusion_y_o_enmienda:

  Año de inclusión o enmienda consignado.

- categoria_nacional:

  Categoría nacional consignada; guiones como NA.

- uicn:

  Categoría UICN consignada; guiones como NA.

- geografia:

  Condición geográfica consignada.

- autor:

  Autoría del nombre científico.

- sinonimos:

  Sinónimos oficiales, conservados como texto multivaluado.

- comentarios_de_referencia:

  Notas y alcance de inclusión de la fuente.

## Source

MINAM (2026). *Listado de Especies de Fauna Silvestre CITES - Perú*.
Ministerio del Ambiente, Dirección General de Diversidad Biológica.
<https://www.gob.pe/institucion/minam/informes-publicaciones/8881590-listado-de-fauna-cites-peru-2026>

## Details

Los conteos por clase y apéndice se validan contra la hoja `Resumen`: 2
actinopterigios, 80 anfibios, 5 antozoos, 301 aves, 44 condrictios, 1
holoturoideo, 112 mamíferos y 32 reptiles. La fuente distingue 493
registros de fauna y 84 hidrobiológicos.

Es una instantánea documental, no una consulta de normativa vigente. Las
categorías nacional y UICN son las consignadas por la fuente; `NA`
significa dato no informado, no ausencia de amenaza o protección.

Se conserva la taxonomía original, incluso cuando la columna `genero`
difiere del género del nombre científico. El motor de concordancia
deriva su género de `especie_nombre_cientifico`. Se retiran espacios
externos y se representan celdas vacías y guiones de categorías como
`NA`. El encabezado científico pierde el sufijo 2026 para mantener el
esquema de la edición 2023. Las hojas `Anexos` y `Resumen` permanecen en
el archivo fuente y no se incorporan como registros de especies.

## Examples

``` r
data(cites_fauna_peru_2026)
table(cites_fauna_peru_2026$apendice)
#> 
#>   I  II III 
#>  55 507  15 
cites_match("Astur bicolor", edition = "2026")
#> # A tibble: 1 × 19
#>   input_index input_name  matched_name accepted_name match_type match_assessment
#>         <int> <chr>       <chr>        <chr>         <chr>      <chr>           
#> 1           1 Astur bico… Astur bicol… Astur bicolor exact      matched         
#> # ℹ 13 more variables: is_cites <lgl>, apendice <chr>, taxon <chr>,
#> #   clase <chr>, familia <chr>, categoria_nacional <chr>, uicn <chr>,
#> #   matched_dist <int>, edition_used <chr>, source_dataset <chr>,
#> #   source_row_id <chr>, source_title <chr>, source_url <chr>
cites_match("Accipiter bicolor", edition = "2023")
#> # A tibble: 1 × 19
#>   input_index input_name  matched_name accepted_name match_type match_assessment
#>         <int> <chr>       <chr>        <chr>         <chr>      <chr>           
#> 1           1 Accipiter … Accipiter b… Accipiter bi… exact      matched         
#> # ℹ 13 more variables: is_cites <lgl>, apendice <chr>, taxon <chr>,
#> #   clase <chr>, familia <chr>, categoria_nacional <chr>, uicn <chr>,
#> #   matched_dist <int>, edition_used <chr>, source_dataset <chr>,
#> #   source_row_id <chr>, source_title <chr>, source_url <chr>
```
