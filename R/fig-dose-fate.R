#' Figure 6 — Dose-modification fate by dose level
#'
#' **Clinical question:** What did toxicity *do* to the dose? Each patient is
#' classified by their most severe dose action across the trial
#' (discontinuation > reduction > interruption > none) and shown as a stacked
#' proportion per dose level. This is the toxicity-to-dosing link the RP2D
#' decision rests on.
#'
#' @param x An `ae_data` object; requires a `mod_type` column.
#' @param related_only Restrict to treatment-related AEs. Default `FALSE`.
#' @return A ggplot object.
#' @export
#' @examples
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' ae_dose_fate(d)
ae_dose_fate <- function(x, related_only = FALSE) {
  require_cols(x, c("id", "dose_level", "mod_type"), "ae_dose_fate")

  ae <- maybe_related(x$ae, related_only)
  sev <- c(none = 0, interruption = 1, reduction = 2, discontinuation = 3)

  fate <- ae |>
    dplyr::filter(!is.na(dose_level)) |>
    dplyr::mutate(sev = sev[as.character(mod_type)]) |>
    dplyr::group_by(id, dose_level) |>
    dplyr::summarise(max_sev = max(sev, na.rm = TRUE), .groups = "drop")

  # patients with no AE record at all -> "none"
  all_pt <- x$pt |> dplyr::select(id, dose_level)
  fate <- all_pt |>
    dplyr::left_join(fate |> dplyr::select(id, max_sev), by = "id") |>
    dplyr::mutate(
      max_sev = tidyr::replace_na(max_sev, 0),
      fate = factor(names(sev)[max_sev + 1],
                    levels = c("none", "interruption", "reduction",
                               "discontinuation"),
                    labels = c("No modification", "Interruption only",
                               "Dose reduction", "Discontinuation")))

  denom <- n_by_dose(x)
  df <- fate |>
    dplyr::count(dose_level, fate, name = "n") |>
    dplyr::left_join(denom, by = "dose_level") |>
    dplyr::mutate(pct = n / N_total * 100)

  fate_cols <- c("No modification" = "#2166ac", "Interruption only" = "#92c5de",
                 "Dose reduction" = "#f4a582", "Discontinuation" = "#b2182b")

  ggplot2::ggplot(df,
      ggplot2::aes(x = dose_level, y = pct, fill = fate)) +
    ggplot2::geom_col(colour = "white", linewidth = 0.3) +
    ggplot2::geom_text(
      ggplot2::aes(label = ifelse(pct >= 6, paste0(round(pct), "%"), "")),
      position = ggplot2::position_stack(vjust = 0.5),
      size = 3, colour = "white", fontface = "bold") +
    ggplot2::geom_text(data = denom,
      ggplot2::aes(x = dose_level, y = -4, label = paste0("N=", N_total)),
      inherit.aes = FALSE, size = 3, colour = "grey30") +
    ggplot2::scale_fill_manual(values = fate_cols, name = "Dose outcome",
                               drop = FALSE) +
    ggplot2::scale_y_continuous(labels = function(v) paste0(v, "%"),
                                limits = c(-6, 100)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(title = "What toxicity did to the dose",
                  subtitle = "Each patient classified by most severe dose action",
                  x = grp_lab(), y = "% of patients") +
    theme_mdictearly()
}
