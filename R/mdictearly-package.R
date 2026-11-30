#' mdictearly: Adverse Event Visualization Toolkit for Early-Phase Oncology Trials
#'
#' A small set of purpose-built figures for adverse-event (AE) reporting in
#' early-phase oncology trials. Map your trial data to the standard schema once
#' with [as_ae_data()], then call one function per figure.
#'
#' @section Figures:
#' \describe{
#'   \item{[ae_worst_grade()]}{Incidence and severity by dose level.}
#'   \item{[ae_pooled_split()]}{Whether splitting CTCAE terms hides burden.}
#'   \item{[ae_grade_by_cycle()]}{When toxicity emerges across cycles.}
#'   \item{[ae_burden()]}{Transient vs. prolonged toxicity (duration-weighted).}
#'   \item{[ae_heatmap()]}{Individual patient longitudinal profile.}
#'   \item{[ae_dose_fate()]}{Dose-modification consequences by dose level.}
#'   \item{[ae_sustainability()]}{Full-dose retention over time (KM-style).}
#'   \item{[ae_swimmer()]}{Per-patient timeline of events and dose changes.}
#' }
#'
#' @keywords internal
"_PACKAGE"

## Quiet R CMD check notes about non-standard evaluation column names.
utils::globalVariables(c(
  ".data", "id", "dose_level", "ae_term", "grade", "cycle", "onset_day",
  "resolve_day", "related", "mod_type", "n_cycles", "trt_duration_day",
  "off_reason", "worst_grade", "grade_lab", "n", "N_total", "pct", "term_group",
  "y_pos", "within_rank", "group_start", "duration", "bar_end", "truncated",
  "n_pts", "first_mod_cycle", "on_full_dose", "cycle_num", "pct_full",
  "N_enrolled", "N_at_risk", "N_full_dose", "fate", "any_rd", "any_ri",
  "burden_score", "total_burden", "n_with_AE", "pct_AE", "y_mid", "y_lo",
  "y_hi", "ae_day", "ae_day_plot", "in_dlt", "ae_label", "ae_short",
  "grade_num", "value", "term", "dl_idx", "y_row",
  "soc", "worst", "mc", "irae_group", "burden",
  "np", "n_pt", "n_g3", "pct_g3plus", "episodes_per_pt", "n_events", "dur",
  "tot", "median_duration_d", "median_onset_d", "term_a", "term_b",
  "red_day", "bar_end", "ylo", "yhi", "band", "marker", "has_g3"
))
