#' Figure 1 — Worst-grade incidence and severity by dose level
#'
#' **Clinical question:** How common and how severe was each toxicity, and does
#' it worsen with dose? Each patient contributes once — their single worst grade
#' across the selected term(s) — so bars are not inflated by recurrence.
#'
#' @param x An `ae_data` object from [as_ae_data()].
#' @param terms Optional character vector of AE terms to pool. `NULL` (default)
#'   pools all terms. Use this to focus on a syndrome, e.g.
#'   `c("Diarrhea", "Colitis")`.
#' @param soc Optional CTCAE category/categories to pool (requires a `soc`
#'   column), e.g. `"Gastrointestinal"`. See [list_groups()].
#' @param preset Optional named preset. Currently `"irae"` pools immune-related
#'   AE terms (see [irae_terms()]).
#' @param related_only Restrict to treatment-related AEs (requires a `related`
#'   column). Default `FALSE`.
#' @param label_min Minimum percentage a segment must reach to be labelled.
#'   Default 5.
#' @param title,subtitle Plot title/subtitle. `NULL` uses sensible defaults.
#' @return A ggplot object.
#' @export
#' @examples
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' ae_worst_grade(d)
#' ae_worst_grade(d, terms = c("Diarrhea", "Colitis"))
#' ae_worst_grade(d, soc = "Gastrointestinal")
ae_worst_grade <- function(x, terms = NULL, soc = NULL, preset = NULL,
                           related_only = FALSE,
                           label_min = 5, title = NULL, subtitle = NULL) {
  require_cols(x, c("id", "dose_level", "ae_term", "grade"), "ae_worst_grade")

  terms <- pick_terms(x, terms, soc, preset)
  ae <- maybe_related(x$ae, related_only)
  if (!is.null(terms)) ae <- ae[ae$ae_term %in% terms, , drop = FALSE]

  denom <- n_by_dose(x)

  worst <- ae |>
    dplyr::filter(!is.na(dose_level), !is.na(grade)) |>
    dplyr::group_by(id, dose_level) |>
    dplyr::summarise(worst_grade = max(grade, na.rm = TRUE), .groups = "drop") |>
    dplyr::mutate(grade_lab = grade_to_label(worst_grade, include_zero = FALSE)) |>
    dplyr::count(dose_level, grade_lab, name = "n") |>
    dplyr::left_join(denom, by = "dose_level") |>
    dplyr::mutate(pct = n / N_total * 100)

  pal <- grade_palette("clinical")

  ttl <- title %||% paste0("Worst-grade adverse event by ", grp_labl())
  sub <- subtitle %||% paste0(
    selection_label(terms, soc, preset),
    " - each patient counted once at their worst grade"
  )

  ggplot2::ggplot(worst,
    ggplot2::aes(x = dose_level, y = pct, fill = grade_lab)) +
    ggplot2::geom_col(colour = "white", linewidth = 0.3) +
    ggplot2::geom_text(
      ggplot2::aes(label = ifelse(pct >= label_min, paste0(round(pct), "%"), "")),
      position = ggplot2::position_stack(vjust = 0.5),
      size = 3, colour = "white", fontface = "bold") +
    ggplot2::geom_text(
      data = denom,
      ggplot2::aes(x = dose_level, y = -4, label = paste0("N=", N_total)),
      inherit.aes = FALSE, size = 3, colour = "grey30") +
    ggplot2::scale_fill_manual(values = pal, name = "Worst grade", drop = FALSE) +
    ggplot2::scale_y_continuous(labels = function(v) paste0(v, "%"),
                                limits = c(-6, 100)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(title = ttl, subtitle = sub, x = grp_lab(),
                  y = "% of patients",
                  caption = paste0("Denominator = all patients enrolled at each ", grp_labl(), ".")) +
    theme_mdictearly()
}

`%||%` <- function(a, b) if (is.null(a)) b else a
