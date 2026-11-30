#' Figure 2 — Pooled vs. split: does term-splitting hide toxicity?
#'
#' **Clinical question:** Does reporting related CTCAE terms separately
#' understate the true syndrome burden? Shows the individual terms side by side
#' (top) against the same patients pooled (bottom). The pooled bar is almost
#' always taller — the point of the figure.
#'
#' @param x An `ae_data` object from [as_ae_data()].
#' @param terms Character vector of related terms to compare, e.g.
#'   `c("Diarrhea", "Colitis", "Enterocolitis")`. Required.
#' @param group_label Name for the pooled syndrome (e.g. "GI toxicity").
#' @param related_only Restrict to treatment-related AEs. Default `FALSE`.
#' @return A patchwork object (two stacked panels).
#' @export
#' @examples
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' ae_pooled_split(d, terms = c("Diarrhea", "Colitis", "Nausea", "Vomiting"),
#'                 group_label = "GI toxicity")
ae_pooled_split <- function(x, terms, group_label = "Pooled",
                            related_only = FALSE) {
  require_cols(x, c("id", "dose_level", "ae_term", "grade"), "ae_pooled_split")
  if (missing(terms) || length(terms) < 2) {
    cli::cli_abort("Supply at least two related {.arg terms} to compare.")
  }

  ae <- maybe_related(x$ae, related_only)
  ae <- ae[ae$ae_term %in% terms, , drop = FALSE]
  denom <- n_by_dose(x)
  pal <- grade_palette("clinical")

  # Split panel: worst grade per patient per term
  split_df <- ae |>
    dplyr::group_by(id, dose_level, ae_term) |>
    dplyr::summarise(worst_grade = max(grade, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(grade_lab = grade_to_label(worst_grade, include_zero = FALSE)) |>
    dplyr::count(dose_level, ae_term, grade_lab, name = "n") |>
    dplyr::left_join(denom, by = "dose_level") |>
    dplyr::mutate(pct = n / N_total * 100)

  pooled_df <- ae |>
    dplyr::group_by(id, dose_level) |>
    dplyr::summarise(worst_grade = max(grade, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(grade_lab = grade_to_label(worst_grade, include_zero = FALSE)) |>
    dplyr::count(dose_level, grade_lab, name = "n") |>
    dplyr::left_join(denom, by = "dose_level") |>
    dplyr::mutate(pct = n / N_total * 100)

  p_top <- ggplot2::ggplot(split_df,
      ggplot2::aes(x = dose_level, y = pct, fill = grade_lab)) +
    ggplot2::geom_col(colour = "white", linewidth = 0.3) +
    ggplot2::facet_wrap(~ ae_term, nrow = 1) +
    ggplot2::scale_fill_manual(values = pal, name = "Worst grade", drop = FALSE) +
    ggplot2::scale_y_continuous(labels = function(v) paste0(v, "%"),
                                limits = c(0, 100)) +
    ggplot2::labs(title = "Reported separately (per CTCAE term)",
                  subtitle = "Each term alone looks modest", x = NULL,
                  y = "% patients") +
    theme_mdictearly(11)

  p_bot <- ggplot2::ggplot(pooled_df,
      ggplot2::aes(x = dose_level, y = pct, fill = grade_lab)) +
    ggplot2::geom_col(colour = "white", linewidth = 0.3) +
    ggplot2::geom_text(
      ggplot2::aes(label = ifelse(pct >= 5, paste0(round(pct), "%"), "")),
      position = ggplot2::position_stack(vjust = 0.5),
      size = 3, colour = "white", fontface = "bold") +
    ggplot2::scale_fill_manual(values = pal, name = "Worst grade", drop = FALSE) +
    ggplot2::scale_y_continuous(labels = function(v) paste0(v, "%"),
                                limits = c(0, 100)) +
    ggplot2::labs(title = paste0("Pooled as one syndrome (", group_label, ")"),
                  subtitle = "Same patients - the true burden", x = grp_lab(),
                  y = "% patients") +
    theme_mdictearly(11)

  patchwork::wrap_plots(p_top, p_bot, ncol = 1) +
    patchwork::plot_layout(guides = "collect") +
    patchwork::plot_annotation(
      title = "How splitting CTCAE terms hides toxicity",
      theme = ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 15))
    )
}
