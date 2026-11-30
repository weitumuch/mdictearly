#' Figure 8 — Per-patient swimmer plot with timed events and dose changes
#'
#' **Clinical question:** For each patient, when did serious toxicity and dose
#' changes actually happen relative to the DLT window? One bar per patient
#' (length = time on treatment), grouped by dose level. Grade >= 3 AEs and dose
#' modifications are plotted at their real day of onset, so events inside *and*
#' after the DLT window are visible together.
#'
#' This directly addresses the "delayed DLT" problem: toxicities that fall after
#' the classical DLT window but still drive dose management.
#'
#' @param x An `ae_data` object; requires `onset_day`. Uses `pt$trt_duration_day`
#'   (or `pt$n_cycles * cycle_days`) for bar length, and `mod_type` for dose-change
#'   markers when present.
#' @param dlt_day Length of the DLT window in days (vertical line + shading).
#'   Default 21.
#' @param cycle_days Days per cycle, used only to derive duration from
#'   `n_cycles` when `trt_duration_day` is absent. Default 21.
#' @param x_cap Cap the day axis; longer bars are truncated with an arrow.
#'   Default 400. Set `Inf` to disable.
#' @param grade_min Minimum grade to plot as an event dot. Default 3.
#' @param label What to label: `"none"`, `"grade4"` (Grade >= 4 events), or
#'   `"modifications"` (the AE term that triggered each dose change). Default
#'   `"none"` — turn labels on once you have subset to a few dose levels, or the
#'   plot becomes crowded.
#' @param related_only Restrict events and dose-change markers to
#'   treatment-related AEs (requires a `related` column). Strongly recommended to
#'   cut clutter. Default `FALSE`.
#' @param base_size Base font size. Default 13; raise for slides.
#' @param dose_levels Optional subset/ordering of dose levels. Subsetting to one
#'   or two levels is the best way to make a legible, labelled figure.
#' @param dose_state Shade the portion of each bar after a patient's first dose
#'   reduction, so the bar visibly drops to a "reduced dose" state at the day it
#'   happened (requires `mod_type`). The specific reduced dose is not encoded -
#'   the data records that a reduction occurred, not the new dose amount. Default
#'   `FALSE`.
#' @return A ggplot object.
#' @export
#' @examples
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' ae_swimmer(d)                                        # all levels, no labels
#' ae_swimmer(d, dose_levels = "DL6", label = "grade4") # focus + labels
#' ae_swimmer(d, dose_levels = "DL6", label = "modifications", dose_state = TRUE)
ae_swimmer <- function(x, dlt_day = 21, cycle_days = 21, x_cap = 400,
                       grade_min = 3,
                       label = c("none", "modifications", "grade4"),
                       related_only = FALSE, base_size = 13,
                       dose_state = FALSE, dose_levels = NULL,
                       mono_colour = NULL, interruption_label = "interruption",
                       label_mods = NULL, facet_dose = FALSE) {
  require_cols(x, c("id", "dose_level", "grade", "onset_day"), "ae_swimmer")
  label <- match.arg(label)

  dls <- dose_levels %||% x$meta$dose_levels

  # ── Bars ────────────────────────────────────────────────────────────────────
  pts <- x$pt |> dplyr::filter(dose_level %in% dls)
  if ("trt_duration_day" %in% names(pts)) {
    pts$duration <- pts$trt_duration_day
  } else if ("n_cycles" %in% names(pts)) {
    pts$duration <- pts$n_cycles * cycle_days
  } else {
    cli::cli_abort("Need {.val trt_duration_day} or {.val n_cycles} in the patient table.")
  }
  pts <- pts |>
    dplyr::filter(!is.na(duration), duration > 0) |>
    dplyr::mutate(truncated = duration > x_cap,
                  bar_end = pmin(duration, x_cap))

  # y positions: within dose level, longest bar on top.
  gap <- 2
  pts <- pts |>
    dplyr::arrange(dose_level, dplyr::desc(duration)) |>
    dplyr::group_by(dose_level) |>
    dplyr::mutate(within_rank = dplyr::row_number()) |>
    dplyr::ungroup()
  if (facet_dose) {
    # each dose level is its own panel -> y is just the within-panel rank
    pts$y_pos <- pts$within_rank
  } else {
    # one stacked plot -> offset each group with a gap between them
    offs <- pts |>
      dplyr::count(dose_level, name = "n_pts") |>
      dplyr::arrange(dose_level) |>
      dplyr::mutate(group_start = cumsum(dplyr::lag(n_pts + gap, default = 0)) + gap / 2)
    pts <- pts |>
      dplyr::left_join(offs |> dplyr::select(dose_level, group_start), by = "dose_level") |>
      dplyr::mutate(y_pos = group_start + within_rank - 1)
  }

  y_hi <- max(pts$y_pos); y_lo <- min(pts$y_pos)

  # ── Events ──────────────────────────────────────────────────────────────────
  ae_src <- maybe_related(x$ae, related_only)
  ev <- ae_src |>
    dplyr::filter(dose_level %in% dls, !is.na(onset_day), grade >= grade_min) |>
    dplyr::left_join(pts |> dplyr::select(id, y_pos, duration), by = "id") |>
    dplyr::filter(!is.na(y_pos), onset_day >= 0, onset_day <= duration + 7) |>
    dplyr::mutate(day = pmin(onset_day, x_cap - 1),
                  in_dlt = onset_day <= dlt_day)

  pal <- dose_palette(x$meta$dose_levels)
  # single-colour bars (dose level already shown by grouping + left labels)
  if (!is.null(mono_colour)) pal <- stats::setNames(rep(mono_colour, length(pal)), names(pal))

  p <- ggplot2::ggplot()
  # subtle alternating background band per dose-level group (only when stacked;
  # facets provide their own grouping)
  if (!facet_dose) {
    bands <- pts |>
      dplyr::group_by(dose_level) |>
      dplyr::summarise(ylo = min(y_pos) - 0.6, yhi = max(y_pos) + 0.6, .groups = "drop") |>
      dplyr::arrange(ylo) |>
      dplyr::mutate(band = dplyr::row_number() %% 2) |>
      dplyr::filter(band == 1)
    p <- p + ggplot2::geom_rect(data = bands,
                       ggplot2::aes(xmin = -Inf, xmax = Inf, ymin = ylo, ymax = yhi),
                       fill = "grey95", inherit.aes = FALSE)
  }
  p <- p +
    ggplot2::annotate("rect", xmin = 0, xmax = dlt_day, ymin = -Inf, ymax = Inf,
                      fill = "#cce5f5", alpha = 0.45) +
    ggplot2::geom_segment(data = pts,
      ggplot2::aes(x = 0, xend = bar_end, y = y_pos, yend = y_pos, colour = dose_level),
      linewidth = 2.4, lineend = "butt") +
    ggplot2::geom_vline(xintercept = dlt_day, colour = "#1f3864", linewidth = 0.9)

  # ── Reduced-dose state: fade the bar after the first dose reduction ──────────
  red_seg <- NULL
  if (dose_state && "mod_type" %in% names(x$ae)) {
    red_seg <- maybe_related(x$ae, related_only) |>
      dplyr::filter(dose_level %in% dls, !is.na(onset_day),
                    mod_type == "reduction") |>
      dplyr::group_by(id) |>
      dplyr::summarise(red_day = suppressWarnings(min(onset_day, na.rm = TRUE)),
                       .groups = "drop") |>
      dplyr::filter(is.finite(red_day)) |>
      dplyr::left_join(pts |> dplyr::select(id, y_pos, bar_end, dose_level), by = "id") |>
      dplyr::filter(!is.na(y_pos), red_day >= 0, red_day < bar_end) |>
      dplyr::mutate(red_day = pmin(red_day, x_cap - 1))
    if (nrow(red_seg)) {
      # white wash over the reduced portion -> lighter "reduced dose" segment
      p <- p + ggplot2::geom_segment(
        data = red_seg,
        ggplot2::aes(x = red_day, xend = bar_end, y = y_pos, yend = y_pos),
        colour = "white", alpha = 0.6, linewidth = 2.4, lineend = "butt")
    }
  }

  # truncation arrows
  if (any(pts$truncated)) {
    p <- p + ggplot2::geom_segment(
      data = dplyr::filter(pts, truncated),
      ggplot2::aes(x = x_cap - 1, xend = x_cap + 4, y = y_pos, yend = y_pos,
                   colour = dose_level),
      arrow = ggplot2::arrow(length = ggplot2::unit(0.1, "cm"), type = "closed"),
      linewidth = 1.2, show.legend = FALSE)
  }

  # event dots: diamond in DLT window, circle after
  p <- p +
    ggplot2::geom_point(data = dplyr::filter(ev, in_dlt),
      ggplot2::aes(x = day, y = y_pos), shape = 23, size = 2.6,
      fill = "#d62728", colour = "white", stroke = 0.5) +
    ggplot2::geom_point(data = dplyr::filter(ev, !in_dlt),
      ggplot2::aes(x = day, y = y_pos), shape = 21, size = 2.6,
      fill = "#d62728", colour = "white", stroke = 0.5)

  # dose modification markers
  if ("mod_type" %in% names(x$ae)) {
    mods <- ae_src |>
      dplyr::filter(dose_level %in% dls, !is.na(onset_day),
                    mod_type %in% c("reduction", "interruption", "discontinuation")) |>
      dplyr::left_join(pts |> dplyr::select(id, y_pos, duration), by = "id") |>
      dplyr::filter(!is.na(y_pos), onset_day >= 0, onset_day <= duration + 7) |>
      dplyr::mutate(day = pmin(onset_day, x_cap - 1),
                    ae_short = short_term(ae_term, n = 30),
                    # split marker heights so a coincident reduction + hold stack
                    # (down-triangle above, up-triangle below) instead of merging
                    # into an ambiguous star at the same point
                    y_mk = y_pos + ifelse(mod_type == "reduction", 0.42, 0.22))
    p <- p +
      ggplot2::geom_point(
        data = dplyr::filter(mods, mod_type == "reduction"),
        ggplot2::aes(x = day, y = y_mk),
        shape = 25, size = 2.8, fill = "#1f3864", colour = "#1f3864") +
      ggplot2::geom_point(
        data = dplyr::filter(mods, mod_type %in% c("interruption","discontinuation")),
        ggplot2::aes(x = day, y = y_mk),
        shape = 24, size = 2.6, fill = "white", colour = "#1f3864", stroke = 0.8)
    mods_lab <- if (!is.null(label_mods)) {
      # when label types are restricted, label only the FIRST such event per
      # patient (repeated step-down reductions still show as markers + the fade)
      dplyr::filter(mods, mod_type %in% label_mods) |>
        dplyr::group_by(id) |> dplyr::slice_min(day, with_ties = FALSE) |> dplyr::ungroup()
    } else mods
    if (label == "modifications" && nrow(mods_lab)) {
      p <- p + ggrepel::geom_text_repel(
        data = mods_lab, ggplot2::aes(x = day, y = y_mk, label = ae_short),
        size = 2.9, colour = "#1f3864", fontface = "italic",
        direction = "both", hjust = 0, nudge_x = 10,
        segment.size = 0.25, segment.colour = "#7090b0",
        min.segment.length = 0, max.overlaps = 30, box.padding = 0.35,
        point.padding = 0.3)
    }
  }

  if (label == "grade4") {
    g4 <- ev |> dplyr::filter(grade >= 4) |>
      dplyr::group_by(id, ae_term) |> dplyr::slice_min(onset_day, with_ties = FALSE) |>
      dplyr::ungroup() |>
      dplyr::mutate(lab = paste0("G", grade, " ", short_term(ae_term)))
    if (nrow(g4)) {
      p <- p + ggrepel::geom_text_repel(
        data = g4, ggplot2::aes(x = day, y = y_pos, label = lab),
        size = 2.9, colour = "#8b0000", fontface = "bold", direction = "y",
        nudge_x = 4, nudge_y = -0.5, segment.size = 0.25, segment.colour = "#cc6666",
        min.segment.length = 0.1, max.overlaps = 30, box.padding = 0.22)
    }
  }

  # dose-level labels down the left (stacked layout only; facets show strips)
  if (!facet_dose) {
    dl_lab <- pts |>
      dplyr::group_by(dose_level) |>
      dplyr::summarise(y_mid = mean(y_pos), .groups = "drop")
    p <- p + ggplot2::geom_text(
      data = dl_lab, ggplot2::aes(x = -4, y = y_mid, label = dose_level, colour = dose_level),
      fontface = "bold", size = 4.4, hjust = 1, show.legend = FALSE)
  }

  cap_txt <- if (is.finite(x_cap)) paste0("Bars truncated at ", x_cap, " days (-> continues).") else ""

  sub <- "Each bar = one patient (length = time on treatment)."
  if (dose_state && !is.null(red_seg) && nrow(red_seg)) {
    sub <- paste0(sub, " Solid bar = starting dose, faded = reduced dose.")
  }
  sub <- paste0(sub, " Blue band = DLT window (days 0-", dlt_day, ").")

  # DLT-window labels + inset key: stacked layout only (they use absolute y).
  if (!facet_dose) {
    p <- p +
      ggplot2::annotate("text", x = dlt_day / 2, y = y_hi + gap * 0.9,
                        label = "DLT window", fontface = "bold", size = 3.3,
                        colour = "#1f3864") +
      ggplot2::annotate("text", x = dlt_day + 6, y = y_hi + gap * 0.9,
                        label = "Post-DLT window", fontface = "bold", size = 3.3,
                        colour = "grey45", hjust = 0)
  }

  # Inset key for the solid vs faded (starting vs reduced dose) distinction.
  # Swatches use the actual bar colour so the key matches the bars.
  if (!facet_dose && dose_state && !is.null(red_seg) && nrow(red_seg)) {
    key_col <- if (is.null(mono_colour)) "grey30" else mono_colour
    span <- if (is.finite(x_cap)) x_cap else max(pts$duration)
    ky <- y_hi + gap * 0.9
    x1 <- span * 0.36; sw <- span * 0.030; gap2 <- span * 0.235
    p <- p +
      ggplot2::annotate("segment", x = x1, xend = x1 + sw, y = ky, yend = ky,
                        colour = key_col, linewidth = 2.6) +
      ggplot2::annotate("text", x = x1 + sw * 1.3, y = ky, label = "Starting dose",
                        hjust = 0, size = 2.9, colour = "grey25") +
      ggplot2::annotate("segment", x = x1 + gap2, xend = x1 + gap2 + sw, y = ky,
                        yend = ky, colour = key_col, linewidth = 2.6) +
      ggplot2::annotate("segment", x = x1 + gap2, xend = x1 + gap2 + sw, y = ky,
                        yend = ky, colour = "white", alpha = 0.6, linewidth = 2.6) +
      ggplot2::annotate("text", x = x1 + gap2 + sw * 1.3, y = ky,
                        label = "Reduced dose", hjust = 0, size = 2.9, colour = "grey25")
  }

  # ── Readable marker legend (dummy off-plot points drive it) ─────────────────
  int_lab <- paste0(toupper(substr(interruption_label, 1, 1)),
                    substr(interruption_label, 2, nchar(interruption_label)))
  mk_lev <- c("Gr >=3 (DLT window)", "Gr >=3 (post-DLT)", "Dose reduction", int_lab)
  leg_df <- data.frame(marker = factor(mk_lev, levels = mk_lev),
                       x = -1000, y = min(pts$y_pos))
  x_top <- if (is.finite(x_cap)) x_cap else max(pts$duration)
  cyc_breaks <- seq(0, x_top, by = 42)

  p <- p +
    ggplot2::geom_point(data = leg_df,
      ggplot2::aes(x = x, y = y, shape = marker, fill = marker),
      colour = "grey25", size = 2.8, inherit.aes = FALSE) +
    ggplot2::scale_shape_manual(values = c(23, 21, 25, 24), name = NULL) +
    ggplot2::scale_fill_manual(values = c("#d62728", "#d62728", "#1f3864", "white"),
                               name = NULL) +
    ggplot2::scale_colour_manual(values = pal, name = grp_lab()) +
    ggplot2::scale_x_continuous(
      limits = c(if (facet_dose) -5 else -18, x_top + 12),
      breaks = cyc_breaks,
      sec.axis = ggplot2::sec_axis(~ . / cycle_days, name = "Cycle",
                                   breaks = cyc_breaks / cycle_days,
                                   labels = function(b) paste0("C", round(b) + 1)),
      expand = c(0, 0)) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::labs(
      title = paste0("Treatment duration and Grade >=3 events by ", grp_labl()),
      subtitle = sub,
      x = "Days from treatment start", y = NULL, caption = cap_txt) +
    ggplot2::guides(colour = "none",
                    shape = ggplot2::guide_legend(override.aes = list(size = 3.2)),
                    fill = ggplot2::guide_legend()) +
    theme_mdictearly(base_size) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.line.y = ggplot2::element_blank(),
      legend.position = "top", legend.justification = "right",
      legend.text = ggplot2::element_text(size = base_size - 3),
      panel.grid.major.x = ggplot2::element_line(colour = "grey90", linewidth = 0.4))

  if (facet_dose) {
    p <- p +
      ggplot2::facet_grid(dose_level ~ ., scales = "free_y", space = "free_y",
                          switch = "y", as.table = TRUE) +
      ggplot2::theme(
        strip.placement = "outside",
        strip.background = ggplot2::element_rect(fill = "grey92", colour = NA),
        strip.text.y.left = ggplot2::element_text(angle = 0, face = "bold",
                                                  colour = "grey25"),
        panel.spacing.y = ggplot2::unit(3, "pt"))
  }
  p
}
