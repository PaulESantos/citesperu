# Run from the package root, then source data-raw/02_crear_backbone_cites.R.
# Source: MINAM, Listado de Fauna CITES Peru 2026
# https://www.gob.pe/institucion/minam/informes-publicaciones/8881590-listado-de-fauna-cites-peru-2026
# The original workbook is retained unchanged; see data-raw/README.md.

path <- "data-raw/8881590-listado-fauna-cites-peru-2026.xlsx"
raw <- readxl::read_excel(path, sheet = "CITES")
stopifnot(ncol(raw) == 17L, nrow(raw) == 577L)

# Keep the same column contract as the 2023 edition, without the year suffix
# in the scientific-name header. Preserve source taxonomy and annotations.
names(raw) <- c(
  "n", "fauna_silvestre_especie_hidrobiologica", "phyllum", "clase",
  "orden", "familia", "genero", "especie_nombre_cientifico", "nombre_comun",
  "apendice", "inclusion_y_o_enmienda", "categoria_nacional", "uicn",
  "geografia", "autor", "sinonimos", "comentarios_de_referencia"
)
cites_fauna_peru_2026 <- dplyr::mutate(
  raw, dplyr::across(where(is.character), ~ dplyr::na_if(trimws(.x), ""))
)
for (column in c("categoria_nacional", "uicn")) {
  missing <- cites_fauna_peru_2026[[column]] %in% c("-", "--")
  cites_fauna_peru_2026[[column]][missing] <- NA_character_
}
stopifnot(
  identical(cites_fauna_peru_2026$n, as.numeric(seq_len(577L))),
  !anyNA(cites_fauna_peru_2026$especie_nombre_cientifico),
  !anyDuplicated(cites_fauna_peru_2026$especie_nombre_cientifico),
  all(cites_fauna_peru_2026$apendice %in% c("I", "II", "III"))
)

# Reconcile all class/appendix cells with the independent source summary.
summary <- suppressMessages(readxl::read_excel(
  path, sheet = "Resumen", range = "B5:F13", col_names = FALSE
))
counts <- table(cites_fauna_peru_2026$clase, cites_fauna_peru_2026$apendice)
expected <- matrix(as.numeric(unlist(summary[1:8, 2:4])), nrow = 8L)
stopifnot(
  identical(rownames(counts), c("ACTINOPTERYGII", "AMPHIBIA", "ANTHOZOA",
    "AVES", "CHONDRICHTHYES", "HOLOTHUROIDEA", "MAMMALIA", "REPTILIA")),
  all(counts == expected),
  all(rowSums(counts) == as.numeric(summary[[5]][1:8])),
  all(colSums(counts) == as.numeric(unlist(summary[9, 2:4]))),
  sum(counts) == as.numeric(summary[[5]][9])
)
save(cites_fauna_peru_2026, file = "data/cites_fauna_peru_2026.rda",
     compress = "xz", version = 2)
message("Fauna 2026: 577 records validated against the source summary.")
