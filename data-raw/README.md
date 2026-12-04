# Preparación reproducible de los datos

## Fauna 2026

Fuente: MINAM (2026), Dirección General de Diversidad Biológica,
[Listado de Fauna CITES Perú 2026](https://www.gob.pe/institucion/minam/informes-publicaciones/8881590-listado-de-fauna-cites-peru-2026).

Archivo original proporcionado localmente:
`8881590-listado-fauna-cites-peru-2026.xlsx` (123863 bytes).
SHA-256: `904d2bcf4c761722344869675900b67b1f12cf780866c1b01bb218580653fdc9`.
Inspección inicial: 2026-12-01. Revisión: 2026-12-03. No se modifica el Excel original.
No se pudo verificar la ficha web durante esta actualización; la procedencia
se documenta con el enlace proporcionado y la cita interna de la hoja Anexos.

Desde la raíz del paquete, con `readxl`, `dplyr`, `stringr`, `tibble` y
`usethis` instalados, ejecutar en este orden:

```r
source("data-raw/03_preparar_fauna_2026.R", encoding = "UTF-8")
source("data-raw/02_crear_backbone_cites.R", encoding = "UTF-8")
```

El primer script importa las 577 filas de la hoja `CITES` (filas Excel 2:578),
conserva 17 columnas y homologa el encabezado del nombre científico al de 2023.
Solo recorta espacios externos, convierte celdas vacías en NA y guiones en
las categorías nacional/UICN en NA. Conserva nombres, sinónimos, notas y
taxonomía de la fuente, incluso las discrepancias entre `genero` y el nombre
científico. El backbone deriva el género del nombre científico.
Verifica identificadores, nombres únicos y todos los conteos por clase y
apéndice contra `Resumen!B5:F13` antes de guardar el dataset.
Las hojas `Anexos` y `Resumen` se conservan en el original como documentación.

El segundo script reconstruye `R/sysdata.rda` a partir de los datasets en
`data/`: fauna 2018, 2019, 2023, 2026 y flora 2018. Cada coincidencia conserva
edición, dataset, número de registro y referencia de publicación.
No regenera ni sustituye los datasets históricos.

La licencia MIT del código no atribuye esa licencia a los documentos del MINAM.

## Verificación de la versión 0.2.0 (2026-12-03)

Se comprobó el SHA-256 del archivo local y se compararon las 577 filas y
17 columnas con el objeto distribuido en `data/`, después de aplicar las
transformaciones descritas arriba: coincidencia completa. Los conteos por
clase y apéndice también coinciden con la hoja `Resumen`.
Esto verifica la fidelidad al archivo local; no autentica su publicación en
Internet. La ficha de Gob.pe y el compendio no pudieron recuperarse durante
la revisión. Antes del envío a CRAN, confirmar la publicación oficial y las
condiciones de redistribución de los datos del MINAM.
