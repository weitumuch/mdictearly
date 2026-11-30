#' Figure 7 — Dose sustainability curve (KM-style)
#'
#' **Clinical question:** How long do patients stay on full dose before an
#' AE forces a change? A stepped curve shows, at each cycle, the percentage of
#' enrolled patients with no AE-driven dose reduction or interruption yet. Using
#' the enrolled denominator makes the curve monotonically non-increasing, like a
#' survival function — the "event" is the first dose modification.
#'
#' @param x An `ae_data` object; requires `mod_type` and either `cycle` or
#'   `onset_day` (to time the first modification). Uses `pt$n_cycles` when
#'   present for the at-risk table.
#' @param max_cycle Highest cycle to display. Default 12.
#' @param min_at_risk Suppress cycles with fewer than this many at-risk patients
#'   in a dose level. Default 3.
#' @return A ggplot object.
#' @export
#' @examples
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' ae_sustainability(d)
ae_sustainability <- function(x, max_cycle = 12, min_at_risk = 3) {
  require_cols(x, c("id", "dose_level", "mod_type"), "ae_sustainability")
  has_cycle <- "cycle" %in% names(x$ae)
  has_onset <- "onset_day" %in% names(x$ae)
  if (!has_cycle && !has_onset) {
    cli::cli_abort("{.fn ae_sustainability} needs a {.val cycle} or {.val onset_day} column.")
  }

  ae <- x$ae
  ae$mod_cycle <- if (has_cycle) ae$cycle else ceiling(ae$onset_day / 21)

  first_mod <- ae |>
    dplyr::filter(mod_type %in% c("reduction", "interruption", "discontinuation"),
                  !is.na(mod_cycle)) |>
    dplyr::group_by(id) |>
    dplyr::summarise(first_mod_cycle = min(mod_cycle, na.rm = TRUE),
                     .groups = "drop")

  pt <- x$pt |>
    dplyr::left_join(first_mod, by = "id") |>
    dplyr::mutate(
      first_mod_cycle = ifelse(is.na(first_mod_cycle), Inf, first_mod_cycle),
      last_cycle = if ("n_cycles" %in% names(x$pt)) x$pt$n_cycles else max_cycle)

  curve <- tidyr::expand_grid(pt, cycle = seq_len(max_cycle)) |>
    dplyr::group_by(dose_level, cycle) |>
    dplyr::summarise(
      N_enrolled  = dplyr::n(),
      N_at_risk   = sum(last_cycle >= cycle, na.rm = TRUE),
      N_full_dose = sum(first_mod_cycle > cycle, na.rm = TRUE),
      pct_full    = N_full_dose / N_enrolled * 100,
      .groups = "drop") |>
    dplyr::filter(N_at_risk >= min_at_risk, !is.na(dose_level))

  pal <- dose_palette(x$meta$dose_levels)

  ggplot2::ggplot(curve,
      ggplot2::aes(x = cycle, y = pct_full, colour = dose_level)) +
    ggplot2::geom_step(linewidth = 1.1) +
    ggplot2::geom_point(size = 2) +
    ggplot2::scale_colour_manual(values = pal, name = grp_lab()) +
    ggplot2::scale_x_continuous(breaks = seq_len(max_cycle),
                                labels = paste0("C", seq_len(max_cycle))) +
    ggplot2::scale_y_continuous(labels = function(v) paste0(v, "%"),
                                limits = c(0, 100)) +
    ggplot2::labs(
      title = paste0("Dose sustainability by ", grp_labl()),
      subtitle = "% of enrolled patients still on full dose (no AE-driven reduction or interruption)",
      x = "Cycle", y = "% on full dose",
      caption = "Enrolled denominator -> monotonically non-increasing. Event = first dose modification.") +
    theme_mdictearly() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
}
