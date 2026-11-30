#' Figure 5 — Patient-level longitudinal heatmap
#'
#' **Clinical question:** Who was affected, when, and how much — the patient-level
#' detail aggregate tables erase. Rows are patients (ordered by total grade
#' burden within dose level); columns are cycles; fill is the worst grade in that
#' patient-cycle. Cells after a patient left treatment are shaded distinctly when
#' `n_cycles` is available.
#'
#' Note: this is individual-level data. For publication, consider randomising row
#' order within dose level or using synthetic data for any public tool.
#'
#' @param x An `ae_data` object; requires a `cycle` column. Uses `pt$n_cycles`
#'   for off-treatment shading when present.
#' @param terms Optional AE terms to pool. `NULL` pools all.
#' @param soc Optional CTCAE category/categories to pool. See [list_groups()].
#' @param preset Optional preset, e.g. `"irae"`. See [irae_terms()].
#' @param max_cycle Highest cycle to display. Default 8.
#' @param dose_levels Optional subset/ordering of dose levels to show.
#' @param related_only Restrict to treatment-related AEs. Default `FALSE`.
#' @param show_offtx Shade cells after a patient's last cycle. Default `TRUE`.
#' @return A ggplot object.
#' @export
#' @examples
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' ae_heatmap(d, terms = c("Diarrhea", "Colitis"))
ae_heatmap <- function(x, terms = NULL, soc = NULL, preset = NULL,
                       max_cycle = 8, dose_levels = NULL,
                       related_only = FALSE, show_offtx = TRUE) {
  require_cols(x, c("id", "dose_level", "grade", "cycle"), "ae_heatmap")

  terms <- pick_terms(x, terms, soc, preset)
  ae <- maybe_related(x$ae, related_only)
  if (!is.null(terms)) ae <- ae[ae$ae_term %in% terms, , drop = FALSE]

  dls <- dose_levels %||% x$meta$dose_levels
  pts <- x$pt |> dplyr::filter(dose_level %in% dls)

  # worst grade per patient-cycle
  cells <- ae |>
    dplyr::filter(dose_level %in% dls, !is.na(cycle),
                  cycle >= 1, cycle <= max_cycle) |>
    dplyr::group_by(id, dose_level, cycle) |>
    dplyr::summarise(worst_grade = max(grade, na.rm = TRUE), .groups = "drop")

  # full grid: every patient × every cycle
  grid <- tidyr::expand_grid(
    pts |> dplyr::select(id, dose_level),
    cycle = seq_len(max_cycle))

  hm <- grid |>
    dplyr::left_join(cells, by = c("id", "dose_level", "cycle")) |>
    dplyr::mutate(worst_grade = tidyr::replace_na(worst_grade, 0))

  # off-treatment shading
  if (show_offtx && "n_cycles" %in% names(pts)) {
    hm <- hm |>
      dplyr::left_join(pts |> dplyr::select(id, n_cycles), by = "id") |>
      dplyr::mutate(off = !is.na(n_cycles) & cycle > n_cycles)
  } else {
    hm$off <- FALSE
  }

  hm <- hm |>
    dplyr::mutate(
      state = dplyr::case_when(
        off ~ "Off treatment",
        TRUE ~ as.character(grade_to_label(worst_grade, include_zero = TRUE))),
      state = factor(state, levels = names(grade_palette("clinical"))))

  # order patients by total burden within dose level
  ord <- hm |>
    dplyr::group_by(id, dose_level) |>
    dplyr::summarise(burden = sum(worst_grade, na.rm = TRUE), .groups = "drop") |>
    dplyr::arrange(dose_level, dplyr::desc(burden)) |>
    dplyr::mutate(y_pos = dplyr::row_number())
  hm <- dplyr::left_join(hm, ord |> dplyr::select(id, y_pos), by = "id")

  pal <- grade_palette("clinical")

  ggplot2::ggplot(hm,
      ggplot2::aes(x = factor(cycle), y = stats::reorder(id, y_pos), fill = state)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.4) +
    ggplot2::facet_grid(dose_level ~ ., scales = "free_y", space = "free_y",
                        switch = "y") +
    ggplot2::scale_fill_manual(values = pal, name = "Worst grade", drop = FALSE) +
    ggplot2::scale_x_discrete(labels = function(v) paste0("C", v)) +
    ggplot2::labs(
      title = "Patient-level toxicity over cycles",
      subtitle = paste0(
        selection_label(terms, soc, preset),
        " - one row per patient, ordered by burden within ", grp_labl()),
      x = "Cycle", y = NULL) +
    theme_mdictearly() +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      strip.placement = "outside",
      strip.text.y.left = ggplot2::element_text(angle = 0, face = "bold"),
      panel.spacing = ggplot2::unit(2, "pt"))
}
