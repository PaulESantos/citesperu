# ==============================================================================
# Generación del Backbone Taxonómico Interno para CITES Perú
#
# Integra nombres aceptados y sinónimos de:
# - cites_fauna_peru_2026 (y ediciones anteriores 2023, 2019, 2018)
# - cites_flora_peru_2018
#
# Genera: R/sysdata.rda (datos internos optimizados para matching ultrarrápido)
# ==============================================================================

library(dplyr)
library(stringr)
library(tibble)

load("data/cites_fauna_peru_2026.rda")
load("data/cites_fauna_peru_2023.rda")
load("data/cites_fauna_peru_2019.rda")
load("data/cites_fauna_peru_2018.rda")
load("data/cites_flora_peru_2018.rda")

parse_canonical_string <- function(x) {
  x <- as.character(x)
  x <- str_replace_all(x, "\r?\n", " ")
  x <- str_trim(x)
  x <- str_remove(x, "^[Xx\u00D7]\\s+")
  x <- str_squish(x)
  
  toks <- unlist(str_split(x, "\\s+"))
  if (length(toks) < 2) return(NULL)
  
  g <- str_to_title(toks[1])
  sp <- tolower(str_remove(toks[2], "[.,;:]$"))
  sp <- str_replace_all(sp, c("á" = "a", "é" = "e", "í" = "i", "ó" = "o", "ú" = "u", "ü" = "u"))
  
  if (!grepl("^[A-Z][a-z]+$", g) || !grepl("^[a-z\\-]+$", sp)) return(NULL)
  
  infra_rank <- NA_character_
  infra_sp <- NA_character_
  
  if (length(toks) >= 4) {
    r <- tolower(toks[3])
    if (r %in% c("var.", "var", "subsp.", "subsp", "ssp.", "ssp", "f.", "fo.", "forma")) {
      infra_rank <- if (r %in% c("subsp.", "subsp", "ssp.", "ssp")) "subsp." else if (r %in% c("var.", "var")) "var." else "f."
      i_sp <- tolower(str_remove(toks[4], "[.,;:]$"))
    i_sp <- str_replace_all(i_sp, c("á" = "a", "é" = "e", "í" = "i", "ó" = "o", "ú" = "u", "ü" = "u"))
      if (grepl("^[a-z\\-]+$", i_sp)) {
        infra_sp <- i_sp
      }
    }
  }
  
  canonical <- if (!is.na(infra_rank) && !is.na(infra_sp)) {
    paste(g, sp, infra_rank, infra_sp)
  } else {
    paste(g, sp)
  }
  
  list(genus = g, species = sp, infra_rank = infra_rank, infraspecies = infra_sp, canonical_name = canonical)
}

# ------------------------------------------------------------------------------
# 1. Construir registros de fauna para cada edición, preservando procedencia
# ------------------------------------------------------------------------------
build_fauna_backbone <- function(data, edition, name_col, appendix_col, id_col,
                                 category_col, source_dataset, source_title, source_url) {
  rows <- list()

  for (i in seq_len(nrow(data))) {
    row <- data[i, ]
    parsed <- parse_canonical_string(row[[name_col]])
    if (is.null(parsed)) next

    provenance <- list(
      source_dataset = source_dataset,
      source_row_id = as.character(row[[id_col]]),
      source_title = source_title,
      source_url = source_url,
      edition = edition
    )

    accepted <- tibble(
      canonical_name = parsed$canonical_name, genus = parsed$genus, species = parsed$species,
      infra_rank = parsed$infra_rank, infraspecies = parsed$infraspecies,
      taxon_status = "accepted", accepted_name = parsed$canonical_name,
      apendice = row[[appendix_col]], taxon = "fauna", clase = row$clase,
      orden = row$orden, familia = row$familia,
      categoria_nacional = row[[category_col]], uicn = row$uicn, autor = row$autor,
      is_cites = TRUE, !!!provenance
    )
    rows[[length(rows) + 1L]] <- accepted

    synonyms <- row$sinonimos
    if (!is.na(synonyms) && nzchar(synonyms)) {
      for (synonym in str_trim(unlist(str_split(synonyms, "[,;\\r\\n]+")))) {
        p_syn <- parse_canonical_string(synonym)
        if (is.null(p_syn) || p_syn$canonical_name == parsed$canonical_name) next
        rows[[length(rows) + 1L]] <- tibble(
          canonical_name = p_syn$canonical_name, genus = p_syn$genus, species = p_syn$species,
          infra_rank = p_syn$infra_rank, infraspecies = p_syn$infraspecies,
          taxon_status = "synonym", accepted_name = parsed$canonical_name,
          apendice = row[[appendix_col]], taxon = "fauna", clase = row$clase,
          orden = row$orden, familia = row$familia,
          categoria_nacional = row[[category_col]], uicn = row$uicn, autor = row$autor,
          is_cites = TRUE, !!!provenance
        )
      }
    }
  }
  bind_rows(rows)
}

df_fauna_2018_backbone <- build_fauna_backbone(
  cites_fauna_peru_2018, "2018", "especie", "ap", "id_especie", "categoria_nacional",
  "cites_fauna_peru_2018", "Listado Fauna CITES Perú - 2018",
  "https://www.gob.pe/institucion/minam/informes-publicaciones/395692-listado-fauna-cites-peru-2018"
)
df_fauna_2019_backbone <- build_fauna_backbone(
  cites_fauna_peru_2019, "2019", "nombre_cientifico", "apendice", "id", "ds_n_004_2014",
  "cites_fauna_peru_2019", "Listado de Fauna CITES Perú 2019",
  "https://www.gob.pe/institucion/minam/informes-publicaciones/395694-listado-de-fauna-cites-peru-2019"
)
df_fauna_2026_backbone <- build_fauna_backbone(
  cites_fauna_peru_2026, "2026", "especie_nombre_cientifico", "apendice", "n", "categoria_nacional",
  "cites_fauna_peru_2026", "Listado de Fauna CITES Perú 2026",
  "https://www.gob.pe/institucion/minam/informes-publicaciones/8881590-listado-de-fauna-cites-peru-2026"
)

df_fauna_2023_backbone <- build_fauna_backbone(
  cites_fauna_peru_2023, "2023", "especie_nombre_cientifico", "apendice", "n", "categoria_nacional",
  "cites_fauna_peru_2023", "Listado de Fauna CITES Perú 2023",
  "https://www.gob.pe/institucion/minam/informes-publicaciones/4109405-listado-de-fauna-cites-peru-2023"
)

# ------------------------------------------------------------------------------
# 2. Procesar Flora 2018 con procedencia de cada fila
# ------------------------------------------------------------------------------
flora_rows <- list()
flora_source <- list(
  source_dataset = "cites_flora_peru_2018",
  source_title = "Listado Flora CITES Perú - 2018",
  source_url = "https://www.gob.pe/institucion/minam/informes-publicaciones/395685-listado-flora-cites-peru-2018",
  edition = "2018"
)
for (i in seq_len(nrow(cites_flora_peru_2018))) {
  row <- cites_flora_peru_2018[i, ]
  parsed <- parse_canonical_string(row$especie)
  if (is.null(parsed)) next
  provenance <- c(list(source_row_id = as.character(row$item)), flora_source)
  flora_rows[[length(flora_rows) + 1L]] <- tibble(
    canonical_name = parsed$canonical_name, genus = parsed$genus, species = parsed$species,
    infra_rank = parsed$infra_rank, infraspecies = parsed$infraspecies,
    taxon_status = "accepted", accepted_name = parsed$canonical_name,
    apendice = row$apendice, taxon = "flora", clase = NA_character_, orden = NA_character_,
    familia = str_to_title(row$familia), categoria_nacional = NA_character_, uicn = NA_character_,
    autor = NA_character_, is_cites = TRUE, !!!provenance
  )
  if (!is.na(row$sinonimia) && nzchar(row$sinonimia)) {
    for (synonym in str_trim(unlist(str_split(row$sinonimia, "[,;\\r\\n]+")))) {
      p_syn <- parse_canonical_string(synonym)
      if (is.null(p_syn) || p_syn$canonical_name == parsed$canonical_name) next
      flora_rows[[length(flora_rows) + 1L]] <- tibble(
        canonical_name = p_syn$canonical_name, genus = p_syn$genus, species = p_syn$species,
        infra_rank = p_syn$infra_rank, infraspecies = p_syn$infraspecies,
        taxon_status = "synonym", accepted_name = parsed$canonical_name,
        apendice = row$apendice, taxon = "flora", clase = NA_character_, orden = NA_character_,
        familia = str_to_title(row$familia), categoria_nacional = NA_character_, uicn = NA_character_,
        autor = NA_character_, is_cites = TRUE, !!!provenance
      )
    }
  }
}
df_flora_2018_backbone <- bind_rows(flora_rows)

# ------------------------------------------------------------------------------
# 3. Consolidar sin borrar versiones ni procedencia histórica
# ------------------------------------------------------------------------------
cites_backbone <- bind_rows(
  df_fauna_2018_backbone,
  df_fauna_2019_backbone,
  df_fauna_2023_backbone,
  df_fauna_2026_backbone,
  df_flora_2018_backbone
)

message("Backbone compilado:")
message("Total registros en backbone: ", nrow(cites_backbone))
message("Aceptados: ", sum(cites_backbone$taxon_status == "accepted"))
message("Sinónimos: ", sum(cites_backbone$taxon_status == "synonym"))
message("Fauna: ", sum(cites_backbone$taxon == "fauna"))
message("Flora: ", sum(cites_backbone$taxon == "flora"))

# Índice auxiliar de géneros; el matching lo filtra después por alcance.
cites_genera <- cites_backbone |>
  filter(taxon_status == "accepted") |>
  distinct(genus, taxon, familia, apendice, edition)

# Guardar en R/sysdata.rda
usethis::use_data(cites_backbone, cites_genera, internal = TRUE, overwrite = TRUE)
message("sysdata.rda guardado exitosamente en R/")
