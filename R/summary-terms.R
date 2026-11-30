#' Per-term numeric summary: frequency, severity, duration, recurrence, timing
#'
#' A term-level companion to [ae_summary()] answering the everyday questions the
#' pooled figures cannot: for each individual AE term, how many patients had it,
#' how often it was Grade >=3, how long it lasted, whether it recurred, and when
#' it started. One row per term (optionally per term x dose level), ranked by
#' frequency.
#'
#' @param x An `ae_data` object.
#' @param n Number of top terms to return (by patients affected). Default 20.
#' @param by_dose Break every term down by dose level. Default `FALSE`.
#' @param soc,preset Restrict the term universe to a category / preset.
#' @param related_only Restrict to treatment-related AEs. Default `FALSE`.
#' @return A data frame of class `ae_term_summary`. Columns include `n_pt`,
#'   `pct`, `pct_g3plus`, `n_events`, `episodes_per_pt`, and (when the data allow)
#'   `median_duration_d`, `median_onset_d`.
#' @export
#' @examples
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' ae_term_summary(d, n = 10)
ae_term_summary <- function(x, n = 20, by_dose = FALSE, soc = NULL,
                            preset = NULL, related_only = FALSE) {
  require_cols(x, c("id", "dose_level", "ae_term", "grade"), "ae_term_summary")
  terms <- pick_terms(x, NULL, soc, preset)

  ae <- maybe_related(x$ae, related_only)
  if (!is.null(terms)) ae <- ae[ae$ae_term %in% terms, , drop = FALSE]
  ae <- ae[!is.na(ae$grade), , drop = FALSE]

  has_dur <- all(c("onset_day", "resolve_day") %in% names(ae))
  has_onset <- "onset_day" %in% names(ae)
  ae$dur <- if (has_dur) pmax(ae$resolve_day - ae$onset_day, 0) else NA_real_

  grp <- if (by_dose) c("ae_term", "dose_level") else "ae_term"

  # worst grade per patient per term (per dose level if requested)
  wg <- ae |>
    dplyr::group_by(dplyr::across(dplyr::all_of(c("id", grp)))) |>
    dplyr::summarise(worst = max(grade, na.rm = TRUE), .groups = "drop")

  denomN <- if (by_dose) NULL else nrow(x$pt)

  agg <- ae |>
    dplyr::group_by(dplyr::across(dplyr::all_of(grp))) |>
    dplyr::summarise(
      n_events = dplyr::n(),
      median_duration_d = if (has_dur) round(stats::median(dur, na.rm = TRUE), 1) else NA_real_,
      median_onset_d = if (has_onset) round(stats::median(onset_day, na.rm = TRUE), 1) else NA_real_,
      .groups = "drop")

  pt_counts <- wg |>
    dplyr::group_by(dplyr::across(dplyr::all_of(grp))) |>
    dplyr::summarise(n_pt = dplyr::n_distinct(id),
                     n_g3 = dplyr::n_distinct(id[worst >= 3]),
                     .groups = "drop")

  out <- dplyr::left_join(pt_counts, agg, by = grp)

  if (by_dose) {
    denom <- n_by_dose(x)
    out <- out |>
      dplyr::left_join(denom, by = "dose_level") |>
      dplyr::mutate(pct = round(n_pt / N_total * 100),
                    pct_g3plus = round(n_g3 / N_total * 100)) |>
      dplyr::select(-N_total)
  } else {
    out <- out |>
      dplyr::mutate(pct = round(n_pt / denomN * 100),
                    pct_g3plus = round(n_g3 / denomN * 100))
  }

  out <- out |>
    dplyr::mutate(episodes_per_pt = round(n_events / n_pt, 2)) |>
    dplyr::arrange(dplyr::desc(n_pt))

  # keep top-n terms (by total frequency across dose levels)
  top <- out |>
    dplyr::group_by(ae_term) |>
    dplyr::summarise(tot = sum(n_pt), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(tot)) |>
    utils::head(n) |>
    dplyr::pull(ae_term)
  out <- out[out$ae_term %in% top, , drop = FALSE]

  # tidy column order
  front <- intersect(c("ae_term", "dose_level", "n_pt", "pct", "pct_g3plus",
                       "n_events", "episodes_per_pt", "median_duration_d",
                       "median_onset_d"), names(out))
  out <- out[, c(front, setdiff(names(out), front)), drop = FALSE]
  out$n_g3 <- NULL
  out <- as.data.frame(out)
  rownames(out) <- NULL

  attr(out, "selection") <- selection_label(NULL, soc, preset)
  class(out) <- c("ae_term_summary", "data.frame")
  out
}

#' @export
print.ae_term_summary <- function(x, ...) {
  cli::cli_h2("Per-term AE summary")
  cli::cli_text("{.emph {attr(x, 'selection')}}")
  print.data.frame(x, row.names = FALSE)
  invisible(x)
}
