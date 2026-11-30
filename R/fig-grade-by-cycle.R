#' Figure 3 — Toxicity emergence across cycles
#'
#' **Clinical question:** *When* does toxicity appear — early, late, or
#' recurring? Worst grade per patient within each cycle, faceted by dose level.
#' The denominator stays fixed at enrolled N so late-cycle bars are not inflated
#' by drop-out.
#'
#' @param x An `ae_data` object; requires a `cycle` column.
#' @param terms Optional AE terms to pool. `NULL` pools all.
#' @param soc Optional CTCAE category/categories to pool. See [list_groups()].
#' @param preset Optional preset, e.g. `"irae"`. See [irae_terms()].
#' @param max_cycle Highest cycle to display. Default 6.
#' @param related_only Restrict to treatment-related AEs. Default `FALSE`.
#' @return A ggplot object.
#' @export
#' @examples
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' ae_grade_by_cycle(d, terms = c("Diarrhea", "Colitis"))
ae_grade_by_cycle <- function(x, terms = NULL, soc = NULL, preset = NULL,
                              max_cycle = 6, related_only = FALSE) {
  require_cols(x, c("id", "dose_level", "grade", "cycle"), "ae_grade_by_cycle")

  terms <- pick_terms(x, terms, soc, preset)
  ae <- maybe_related(x$ae, related_only)
  if (!is.null(terms)) ae <- ae[ae$ae_term %in% terms, , drop = FALSE]
  denom <- n_by_dose(x)

  df <- ae |>
    dplyr::filter(!is.na(cycle), cycle >= 1, cycle <= max_cycle,
                  !is.na(dose_level)) |>
    dplyr::group_by(id, dose_level, cycle) |>
    dplyr::summarise(worst_grade = max(grade, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(grade_lab = grade_to_label(worst_grade, include_zero = FALSE),
                  cycle_lab = factor(paste0("C", cycle),
                                     levels = paste0("C", seq_len(max_cycle)))) |>
    dplyr::count(dose_level, cycle_lab, grade_lab, name = "n") |>
    dplyr::left_join(denom, by = "dose_level") |>
    dplyr::mutate(pct = n / N_total * 100)

  pal <- grade_palette("clinical")

  ggplot2::ggplot(df,
      ggplot2::aes(x = cycle_lab, y = pct, fill = grade_lab)) +
    ggplot2::geom_col(colour = "white", linewidth = 0.3) +
    ggplot2::facet_wrap(~ dose_level, nrow = 1) +
    ggplot2::scale_fill_manual(values = pal, name = "Worst grade", drop = FALSE) +
    ggplot2::scale_y_continuous(labels = function(v) paste0(v, "%"),
                                limits = c(0, 100)) +
    ggplot2::labs(
      title = paste0("When does toxicity emerge? Worst grade by cycle and ", grp_labl()),
      subtitle = paste0(
        selection_label(terms, soc, preset),
        " - denominator fixed at enrolled N (no drop-out inflation)"),
      x = "Cycle", y = "% patients",
      caption = "A patient may appear in several cycle bars (worst grade within each cycle).") +
    theme_mdictearly()
}
