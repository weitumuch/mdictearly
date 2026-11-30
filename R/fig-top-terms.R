#' Figure 9 - Most frequent AE terms (ranked)
#'
#' **Clinical question:** At each dose level, what are the most common individual
#' AEs, and how severe? Unlike the pooling figures, this operates at the level of
#' single CTCAE terms - the everyday "top adverse events" bar chart.
#'
#' **Reads as.** Horizontal bars, one per AE term, ordered by the percentage of
#' patients affected (each patient counted once per term, at their worst grade);
#' colour is the worst grade, so the red portion is the Grade >=3 share. Optionally
#' faceted by dose level with a shared term order for easy comparison.
#'
#' @param x An `ae_data` object.
#' @param n Number of top terms to show (by overall frequency). Default 15.
#' @param by_dose Facet by dose level (shared term order). Default `FALSE`.
#' @param dose_levels Optional subset/ordering of dose levels.
#' @param grade_min Only count AEs at or above this grade. Default 1 (all).
#' @param soc,preset Optional category / preset to restrict the term universe
#'   (e.g. rank only GI terms, or only irAEs). See [list_groups()], [irae_terms()].
#' @param related_only Restrict to treatment-related AEs. Default `FALSE`.
#' @return A ggplot object.
#' @export
#' @examples
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' ae_top_terms(d, n = 12)
#' ae_top_terms(d, n = 10, by_dose = TRUE)
ae_top_terms <- function(x, n = 15, by_dose = FALSE, dose_levels = NULL,
                         grade_min = 1, soc = NULL, preset = NULL,
                         related_only = FALSE) {
  require_cols(x, c("id", "dose_level", "ae_term", "grade"), "ae_top_terms")
  terms <- pick_terms(x, NULL, soc, preset)

  ae <- maybe_related(x$ae, related_only)
  if (!is.null(terms)) ae <- ae[ae$ae_term %in% terms, , drop = FALSE]
  dls <- dose_levels %||% x$meta$dose_levels
  ae <- ae[ae$dose_level %in% dls & !is.na(ae$grade) & ae$grade >= grade_min, ,
           drop = FALSE]

  # worst grade per patient per term
  wg <- ae |>
    dplyr::group_by(id, dose_level, ae_term) |>
    dplyr::summarise(worst = max(grade, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(grade_lab = grade_to_label(worst, include_zero = FALSE))

  # overall ranking (by distinct patients affected)
  rank <- wg |>
    dplyr::distinct(id, ae_term) |>
    dplyr::count(ae_term, name = "np") |>
    dplyr::arrange(dplyr::desc(np))
  top <- utils::head(rank$ae_term, n)

  wg <- wg |>
    dplyr::filter(ae_term %in% top) |>
    dplyr::mutate(ae_term = factor(ae_term, levels = rev(top)))

  if (by_dose) {
    denom <- n_by_dose(x) |> dplyr::filter(dose_level %in% dls)
    df <- wg |>
      dplyr::count(dose_level, ae_term, grade_lab, name = "n") |>
      dplyr::left_join(denom, by = "dose_level") |>
      dplyr::mutate(pct = n / N_total * 100)
  } else {
    N_all <- nrow(x$pt[x$pt$dose_level %in% dls, , drop = FALSE])
    df <- wg |>
      dplyr::count(ae_term, grade_lab, name = "n") |>
      dplyr::mutate(pct = n / N_all * 100)
  }

  pal <- grade_palette("clinical")
  sub <- paste0(selection_label(NULL, soc, preset),
                if (grade_min > 1) paste0(" | Grade >=", grade_min, " only") else "",
                " | each patient counted once per term at worst grade")

  p <- ggplot2::ggplot(df, ggplot2::aes(x = pct, y = ae_term, fill = grade_lab)) +
    ggplot2::geom_col(colour = "white", linewidth = 0.2) +
    ggplot2::scale_fill_manual(values = pal, name = "Worst grade", drop = FALSE) +
    ggplot2::scale_x_continuous(labels = function(v) paste0(v, "%"),
                                expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::labs(
      title = paste0("Most frequent AE terms (top ", length(top), ")"),
      subtitle = sub, x = "% of patients affected", y = NULL,
      caption = paste0("Denominator = patients enrolled (per ", grp_labl(), " when faceted).")) +
    theme_mdictearly()
  if (by_dose) p <- p + ggplot2::facet_wrap(~ dose_level, nrow = 1)
  p
}
