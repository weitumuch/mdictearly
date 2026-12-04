# Internal helpers shared across figures.

# Grouping label for axis/legend/title text. Defaults to "Dose level" but can be
# set (e.g. to "Cohort") via options(mdictearly.group_label = "Cohort") so the same
# figures read correctly for non-dose groupings.
grp_lab  <- function() getOption("mdictearly.group_label", "Dose level")   # title case
grp_labl <- function() tolower(grp_lab())                              # lower case

# Patient denominator per dose level (enrolled patients).
n_by_dose <- function(x) {
  d <- x$pt
  out <- dplyr::count(d, dose_level, name = "N_total")
  dplyr::filter(out, !is.na(dose_level))
}

# Require that an ae_data object has the columns a figure needs, else abort
# with a message that tells the user exactly how to fix it.
require_cols <- function(x, cols, fig) {
  if (!inherits(x, "ae_data")) {
    cli::cli_abort("{.arg x} must be an {.cls ae_data} object from {.fn as_ae_data}.")
  }
  missing <- cols[!cols %in% names(x$ae)]
  if (length(missing)) {
    cli::cli_abort(c(
      "{.fn {fig}} needs AE column{?s} {.val {missing}}.",
      "i" = "Provide {?it/them} in {.fn as_ae_data}, e.g. {.code as_ae_data(ae, {missing[1]} = \"your_col\")}.",
      "i" = "Run {.code available_figures(x)} to see what each dataset supports."
    ))
  }
  invisible(TRUE)
}

# Filter AE records to related-only if requested and the column exists.
maybe_related <- function(ae, related_only) {
  if (isTRUE(related_only) && "related" %in% names(ae)) {
    ae <- ae[isTRUE_vec(ae$related), , drop = FALSE]
  }
  ae
}
isTRUE_vec <- function(v) !is.na(v) & (v == TRUE | v == 1 | v == "Y" | v == "yes")

# A short label, trimming long AE terms for annotation.
short_term <- function(x, n = 22) {
  ifelse(nchar(x) > n, paste0(substr(x, 1, n - 1), "..."), x)
}

# Standard caption noting the denominator.
denom_caption <- function(text = paste0("Denominator = all patients enrolled at each ", grp_labl(), ".")) {
  ggplot2::labs(caption = text)
}

# Coerce an adjudication flag to logical, tolerating the forms trials use:
# TRUE/FALSE, "Y"/"N", "YES"/"NO", 1/0, and ADaM's "Y"/"" convention.
as_flag <- function(x) {
  if (is.logical(x)) return(x)
  if (is.numeric(x)) return(x == 1)
  u <- toupper(trimws(as.character(x)))
  out <- rep(NA, length(u))
  out[u %in% c("Y", "YES", "TRUE", "T", "1", "RELATED")]            <- TRUE
  out[u %in% c("N", "NO", "FALSE", "F", "0", "NOT RELATED", "")]    <- FALSE
  out
}
