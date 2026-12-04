#' Verificación Booleana de Inclusión en los Apéndices CITES del Perú
#'
#' @description
#' Comprueba de forma vectorizada si cada uno de los nombres científicos consultados se
#' encuentra incluido en los Apéndices CITES del Perú como taxón aceptado o sinónimo oficial
#' sin calificadores de incertidumbre. Las coincidencias por género, sufijo o aproximación
#' deben revisarse con \code{cites_match()} y no devuelven \code{TRUE} en esta función.
#'
#' @param splist Vector de caracteres con nombres científicos, o un \code{data.frame} con
#'   una columna de nombres taxonómicos.
#' @param taxon Subconjunto de evaluación: \code{"all"} (fauna y flora, por defecto),
#'   \code{"fauna"} o \code{"flora"}.
#' @param edition Edición del listado: `"latest"` (fauna 2026 y flora 2018),
#'   `"all"`, `"2026"`, `"2023"`, `"2019"` o `"2018"`.
#'   Las ediciones 2019, 2023 y 2026 contienen solo fauna.
#'   Véase [cites_match()] para la prioridad entre ediciones.
#' @param allow_synonyms Si es \code{TRUE} (por defecto), considera válidos los sinónimos
#'   oficiales registrados en los documentos del MINAM.
#'
#' @return Un vector lógico (\code{TRUE}, \code{FALSE} o \code{NA}) con la misma longitud
#'   que el vector de nombres (o tantas posiciones como filas de la tabla).
#'   `NA` indica una entrada ausente, vacía o compuesta solo de espacios.
#'   `FALSE` incluye nombres no encontrados y coincidencias que requieren
#'   validación; no implica ausencia de protección legal.
#'
#' @examples
#' # Entradas inciertas y ausentes
#' is_cites(c("Astur bicolor", "Touit sp.", "Tremarctos ornatu", NA, ""),
#'          edition = "2026")
#'
#' # Consulta vectorizada simple
#' is_cites(c(
#'   "Tremarctos ornatus",
#'   "Swietenia macrophylla",
#'   "Canis lupus familiaris",
#'   "Homo sapiens"
#' ))
#'
#' # Consulta diferenciando fauna y flora
#' is_cites("Tremarctos ornatus", taxon = "fauna")
#' is_cites("Tremarctos ornatus", taxon = "flora")
#'
#' @export
is_cites <- function(splist,
                     taxon = c("all", "fauna", "flora"),
                     edition = c("latest", "all", "2026", "2023", "2019", "2018"),
                     allow_synonyms = TRUE) {
  taxon   <- match.arg(taxon)
  edition <- match.arg(edition)

  # Si la entrada es nula o vacía
  if (length(splist) == 0L) return(logical())

  # Ejecutar el motor sin búsqueda difusa; después aceptar solo coincidencias confirmadas.
  res <- cites_match(
    splist,
    taxon = taxon,
    edition = edition,
    max_dist = 0,
    allow_synonyms = allow_synonyms,
    output = "standard"
  )

  out <- res$match_type %in% c("exact", "synonym") &
    res$match_assessment == "matched"
  invalid_input <- is.na(res$input_name) | !nzchar(trimws(res$input_name))
  out[invalid_input] <- NA
  out
}

#' @rdname is_cites
#' @export
is_cites_pe <- is_cites

#' @rdname is_cites
#' @export
cites_is_cites <- is_cites
