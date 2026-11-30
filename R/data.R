#' Synthetic early-phase oncology AE dataset
#'
#' A fully synthetic dataset (not derived from any real trial) used in examples
#' and the Shiny app. It is structured to exercise every figure: dose-response
#' in incidence and severity, cycle timing, AE durations, dose modifications, and
#' treatment durations across six ascending dose levels.
#'
#' @format A list with two data frames:
#' \describe{
#'   \item{ae}{One row per AE record with columns `id`, `dose_level`, `ae_term`,
#'     `soc`, `grade`, `cycle`, `onset_day`, `resolve_day`, `related`,
#'     `mod_type`.}
#'   \item{pt}{One row per patient with columns `id`, `dose_level`, `n_cycles`,
#'     `trt_duration_day`.}
#' }
#' @source Simulated with `data-raw/make_synthetic.R` (seed 226).
#' @examples
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' available_figures(d)
"ae_example"
