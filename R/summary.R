#' Numeric summary to accompany the figures
#'
#' Produces the headline numbers behind the figures for a given AE selection,
#' one row per dose level plus an "All" row: patients enrolled, percentage with
#' any AE and with Grade >=3, a worst-grade breakdown, and — when the data
#' support them — dose-modification and full-dose-retention statistics. Use it to
#' caption a figure or drop a table beside it.
#'
#' @param x An `ae_data` object.
#' @param terms,soc,preset Selection, resolved exactly as in the figures (see
#'   [ae_worst_grade()], [list_groups()], [irae_terms()]). `NULL` = all terms.
#' @param related_only Restrict to treatment-related AEs. Default `FALSE`.
#' @return A data frame (one row per dose level, plus `All`) of class
#'   `ae_summary`.
#' @export
#' @examples
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' ae_summary(d, soc = "Gastrointestinal")
ae_summary <- function(x, terms = NULL, soc = NULL, preset = NULL,
                       related_only = FALSE) {
  require_cols(x, c("id", "dose_level", "ae_term", "grade"), "ae_summary")
  terms <- pick_terms(x, terms, soc, preset)

  ae <- maybe_related(x$ae, related_only)
  if (!is.null(terms)) ae <- ae[ae$ae_term %in% terms, , drop = FALSE]

  pt <- x$pt
  has_mod   <- "mod_type" %in% names(x$ae)
  has_time  <- "cycle" %in% names(x$ae) || "onset_day" %in% names(x$ae)

  # worst grade per patient (of the selection)
  wg <- ae |>
    dplyr::filter(!is.na(grade)) |>
    dplyr::group_by(id, dose_level) |>
    dplyr::summarise(worst = max(grade, na.rm = TRUE), .groups = "drop")

  # first dose modification cycle per patient (for full-dose retention)
  if (has_mod) {
    src <- maybe_related(x$ae, related_only)
    src$mc <- if ("cycle" %in% names(src)) src$cycle else
      if ("onset_day" %in% names(src)) ceiling(src$onset_day / 21) else NA_integer_
    firstmod <- src |>
      dplyr::filter(mod_type %in% c("reduction", "interruption", "discontinuation")) |>
      dplyr::group_by(id) |>
      dplyr::summarise(first_mod_cycle = suppressWarnings(min(mc, na.rm = TRUE)),
                       .groups = "drop")
  }

  per_dl <- function(ids, dl_name) {
    N <- length(ids)
    w <- wg$worst[wg$id %in% ids]
    row <- data.frame(
      dose_level = dl_name,
      N          = N,
      pct_any    = round(mean(ids %in% wg$id) * 100),
      pct_g3plus = round(mean(ids %in% wg$id[wg$worst >= 3]) * 100),
      g1 = sum(w == 1), g2 = sum(w == 2), g3 = sum(w == 3),
      g4 = sum(w == 4), g5 = sum(w == 5),
      stringsAsFactors = FALSE)
    if (has_mod) {
      modded <- firstmod$id[firstmod$id %in% ids]
      row$pct_dose_mod <- round(mean(ids %in% modded) * 100)
      fmc <- firstmod$first_mod_cycle[firstmod$id %in% ids]
      row$median_cycle_first_mod <- if (length(fmc)) stats::median(fmc) else NA_real_
    }
    row
  }

  dls <- x$meta$dose_levels
  rows <- lapply(dls, function(dl) {
    ids <- pt$id[pt$dose_level == dl]
    per_dl(ids, dl)
  })
  all_row <- per_dl(pt$id, "All")
  out <- do.call(rbind, c(rows, list(all_row)))
  rownames(out) <- NULL

  attr(out, "selection") <- selection_label(terms, soc, preset)
  attr(out, "related_only") <- related_only
  class(out) <- c("ae_summary", "data.frame")
  out
}

#' @export
print.ae_summary <- function(x, ...) {
  cli::cli_h2("AE numeric summary")
  cli::cli_text("{.emph {attr(x, 'selection')}}",
                if (isTRUE(attr(x, "related_only"))) " (related only)" else "")
  print.data.frame(x, row.names = FALSE)
  invisible(x)
}
