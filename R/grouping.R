# ─────────────────────────────────────────────────────────────────────────────
# AE grouping: pool terms by explicit list, CTCAE category (SOC), or a preset
# such as immune-related AEs (irAE). All pooling figures resolve their selection
# through pick_terms() so the behaviour is identical everywhere.
# ─────────────────────────────────────────────────────────────────────────────

#' Immune-related AE reference list
#'
#' A curated mapping of AE terms commonly reported as immune-related adverse
#' events (irAEs), grouped by affected organ system. Shipped as an editable CSV
#' (`inst/extdata/irae_terms.csv`) so sites can extend it.
#'
#' @param group Optional character vector of irAE groups to return (e.g.
#'   `"Gastrointestinal"`). `NULL` returns all.
#' @return A character vector of AE terms (when `group` is length 1 or `NULL`),
#'   or the full reference data frame if `as_table = TRUE`.
#' @param as_table Return the full `irae_group`/`ae_term` data frame instead of a
#'   term vector.
#' @export
#' @examples
#' head(irae_terms())
#' irae_terms("Gastrointestinal")
#' irae_terms(as_table = TRUE)
irae_terms <- function(group = NULL, as_table = FALSE) {
  path <- system.file("extdata", "irae_terms.csv", package = "mdictearly")
  if (path == "") path <- file.path("inst", "extdata", "irae_terms.csv")  # dev
  ref <- utils::read.csv(path, stringsAsFactors = FALSE)
  if (as_table) return(ref)
  if (!is.null(group)) ref <- ref[ref$irae_group %in% group, , drop = FALSE]
  unique(ref$ae_term)
}

#' List the AE groupings available for a dataset
#'
#' Reports which pooling options a dataset supports: the CTCAE categories present
#' in its `soc` column (if any) and the irAE preset.
#'
#' @param x An `ae_data` object.
#' @return A list with `soc` (categories present, or `NULL`) and `presets`.
#' @export
#' @examples
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' list_groups(d)
list_groups <- function(x) {
  stopifnot(inherits(x, "ae_data"))
  soc <- if ("soc" %in% names(x$ae)) sort(unique(x$ae$soc[!is.na(x$ae$soc)])) else NULL
  list(soc = soc, presets = "irae")
}

# Resolve a term selection to a character vector (or NULL = all terms).
# Precedence is intersection: start from all terms present, then narrow by each
# supplied filter. Warns (and returns NULL = all) if a filter matches nothing.
pick_terms <- function(x, terms = NULL, soc = NULL, preset = NULL) {
  present <- unique(x$ae$ae_term)
  keep <- present

  if (!is.null(preset)) {
    preset <- match.arg(preset, c("irae"))
    pt <- switch(preset, irae = irae_terms())
    hit <- intersect(keep, pt)
    if (!length(hit)) {
      cli::cli_warn("No {.val {preset}} terms found in the data; ignoring preset.")
    } else keep <- hit
  }

  if (!is.null(soc)) {
    if (!"soc" %in% names(x$ae)) {
      cli::cli_warn("No {.val soc} column in the data; ignoring {.arg soc} filter.")
    } else {
      soc_terms <- unique(x$ae$ae_term[x$ae$soc %in% soc])
      hit <- intersect(keep, soc_terms)
      if (!length(hit)) {
        cli::cli_warn("No terms in category {.val {soc}}; ignoring {.arg soc} filter.")
      } else keep <- hit
    }
  }

  if (!is.null(terms)) {
    hit <- intersect(keep, terms)
    if (!length(hit)) {
      cli::cli_warn("None of the supplied {.arg terms} are present; ignoring.")
    } else keep <- hit
  }

  # NULL when nothing narrowed (all terms) — keeps downstream logic simple.
  if (setequal(keep, present)) NULL else keep
}

# A human label for the current selection, for subtitles.
selection_label <- function(terms = NULL, soc = NULL, preset = NULL) {
  if (!is.null(preset)) return(paste0("Preset: ", toupper(preset)))
  if (!is.null(soc))    return(paste0("Category: ", paste(soc, collapse = " + ")))
  if (!is.null(terms))  return(paste0("Pooled: ", paste(terms, collapse = " + ")))
  "All AE terms pooled"
}
