#' Figure 4 — Toxicity burden: transient vs. prolonged
#'
#' **Clinical question:** Grade alone cannot tell a 2-day Grade 3 event from a
#' 3-week one. Burden weights each AE by its duration and severity, then shows
#' (top) the proportion of patients affected and (bottom) the burden
#' distribution among those affected.
#'
#' Burden score per patient = sum over AEs of `duration_days * grade_weight`,
#' with Grade 1-2 weighted 1 and Grade 3-4 weighted 2.
#'
#' Grade 5 events are EXCLUDED from the score. A Grade 5 event is death, which
#' has no meaningful duration, so weighting it by days is incoherent; deaths are
#' counted and reported separately in the subtitle.
#'
#' @param x An `ae_data` object; requires `onset_day` and `resolve_day`.
#' @param terms Optional AE terms to pool. `NULL` pools all.
#' @param soc Optional CTCAE category/categories to pool. See [list_groups()].
#' @param preset Optional preset, e.g. `"irae"`. See [irae_terms()].
#' @param related_only Restrict to treatment-related AEs. Default `FALSE`.
#' @param style `"box"` (violin + box) or `"dots"` (one dot per patient, better
#'   for the small per-level cohorts typical of dose escalation).
#' @param top_metric `"any"` (% of patients with any qualifying AE) or
#'   `"g3plus"` (% with a Grade >=3 AE).
#' @param weights Four numbers - the severity weight for Grade 1, 2, 3 and 4.
#'   There is no consensus weighting, so this is deliberately a parameter: the
#'   default `c(1, 1, 2, 2, 2)` matches the original figure, while
#'   `c(1, 1, 2, 2.5, 3)` reflects the alternative proposed in review.
#' @return A patchwork object (two stacked panels).
#' @export
#' @examples
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' ae_burden(d, terms = c("Diarrhea", "Colitis"))
ae_burden <- function(x, terms = NULL, soc = NULL, preset = NULL,
                      related_only = FALSE, style = c("box", "dots"),
                      top_metric = c("any", "g3plus"),
                      weights = c(1, 1, 2, 2)) {
  require_cols(x, c("id", "dose_level", "grade", "onset_day", "resolve_day"),
               "ae_burden")
  style <- match.arg(style); top_metric <- match.arg(top_metric)
  if (length(weights) == 5) weights <- weights[1:4]   # tolerate the old 5-value form
  if (length(weights) != 4 || !is.numeric(weights))
    stop("`weights` must be 4 numbers - the weight for Grade 1, 2, 3 and 4. ",
         "Grade 5 (death) is excluded from the burden score.", call. = FALSE)

  terms <- pick_terms(x, terms, soc, preset)
  ae <- maybe_related(x$ae, related_only)
  if (!is.null(terms)) ae <- ae[ae$ae_term %in% terms, , drop = FALSE]

  n_death <- sum(ae$grade >= 5, na.rm = TRUE)
  per_pt <- ae |>
    dplyr::filter(!is.na(onset_day), !is.na(resolve_day), !is.na(grade),
                  grade < 5) |>          # death has no duration - see note above
    dplyr::mutate(
      duration = pmax(resolve_day - onset_day, 1),
      weight   = weights[pmin(pmax(as.integer(grade), 1L), 4L)],
      burden_score = duration * weight) |>
    dplyr::group_by(id, dose_level) |>
    dplyr::summarise(total_burden = sum(burden_score, na.rm = TRUE),
                     .groups = "drop")

  g3_ids <- unique(ae$id[!is.na(ae$grade) & ae$grade >= 3])

  # Bring in patients with zero burden (enrolled but no qualifying AE)
  full <- x$pt |>
    dplyr::select(id, dose_level) |>
    dplyr::left_join(per_pt, by = c("id", "dose_level")) |>
    dplyr::mutate(total_burden = tidyr::replace_na(total_burden, 0),
                  has_g3 = id %in% g3_ids)

  summ <- full |>
    dplyr::group_by(dose_level) |>
    dplyr::summarise(N_total = dplyr::n(),
                     n_with_AE = if (top_metric == "g3plus") sum(has_g3)
                                 else sum(total_burden > 0),
                     pct_AE = n_with_AE / N_total * 100, .groups = "drop")
  top_lab <- if (top_metric == "g3plus") "% with Grade >=3 AE" else "% affected"

  nz <- dplyr::filter(full, total_burden > 0)
  pal <- dose_palette(levels(full$dose_level))

  p_top <- ggplot2::ggplot(summ,
      ggplot2::aes(x = dose_level, y = pct_AE, fill = dose_level)) +
    ggplot2::geom_col(width = 0.65, show.legend = FALSE) +
    ggplot2::geom_text(
      ggplot2::aes(label = paste0(round(pct_AE), "%\n(", n_with_AE, "/", N_total, ")")),
      vjust = -0.25, size = 3, colour = "grey30") +
    (if (style == "dots") ggplot2::scale_fill_manual(values =
        stats::setNames(rep("#4a6b8a", length(pal)), names(pal)))
     else ggplot2::scale_fill_manual(values = pal)) +
    ggplot2::scale_y_continuous(labels = function(v) paste0(v, "%"),
                                breaks = seq(0, 100, 25),
                                # a percentage cannot exceed 100; cap the axis
                                limits = c(0, min(118, max(summ$pct_AE) * 1.25 + 5)),
                                expand = c(0, 0)) +
    ggplot2::labs(title = "Toxicity burden: how many, and how much",
                  subtitle = paste0("Top: ", top_lab,
                                    " - Bottom: burden per patient (sqrt scale)"),
                  x = NULL, y = top_lab) +
    theme_mdictearly() +
    ggplot2::theme(axis.text.x = ggplot2::element_blank(),
                   axis.ticks.x = ggplot2::element_blank(),
                   axis.line.x = ggplot2::element_blank())

  p_bot <- ggplot2::ggplot(nz,
      ggplot2::aes(x = dose_level, y = total_burden))
  if (style == "dots") {
    # small samples: show every patient as a dot (+ a median crossbar), one colour
    p_bot <- p_bot +
      ggplot2::stat_summary(fun = stats::median, geom = "crossbar", width = 0.5,
                            colour = "grey55", linewidth = 0.4) +
      ggplot2::geom_jitter(width = 0.12, height = 0, size = 2.6, alpha = 0.85,
                           colour = "#2166ac")
  } else {
    p_bot <- p_bot +
      ggplot2::geom_violin(ggplot2::aes(fill = dose_level), alpha = 0.4, colour = NA,
                           scale = "width", width = 0.65) +
      ggplot2::geom_boxplot(width = 0.15, outlier.size = 1, alpha = 0.7,
                            colour = "grey30", show.legend = FALSE) +
      ggplot2::scale_fill_manual(values = pal, guide = "none")
  }
  p_bot <- p_bot +
    ggplot2::scale_y_sqrt() +
    ggplot2::labs(x = grp_lab(), y = "Burden score (sqrt scale)",
                  caption = paste0("Burden = sum of (duration in days x grade weight); weights G1-G4 = ",
                                   paste(weights, collapse = "/"), ".\n",
                                   if (n_death > 0)
                                     paste0("Grade 5 events (n = ", n_death,
                                            ") are excluded - death has no duration - and are reported separately.")
                                   else "Grade 5 events are excluded from the score - death has no duration.")) +
    theme_mdictearly()

  patchwork::wrap_plots(p_top, p_bot, ncol = 1) +
    patchwork::plot_layout(heights = c(1, 2))
}
