# ---------------------------------------------------------------------------
# Generate one representative figure per INFORMATION DOMAIN for the README.
#
# The domains, not the figures, are the unit of the standard: a domain says
# what must be conveyed, and more than one figure can convey it. Domain G has
# no figure here on purpose - this dataset has no dosing records, and a figure
# can only be required if the data beneath it are collected.
#
# Run with:  Rscript data-raw/make_domain_figures.R
# ---------------------------------------------------------------------------
suppressMessages(pkgload::load_all(".", quiet = TRUE))
suppressMessages({library(ggplot2); library(dplyr)})
OUT <- "man/figures"; dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
d <- as_ae_data(ae_example$ae, ae_example$pt)

save_fig <- function(name, plot, w = 9, h = 5.4) {
  f <- file.path(OUT, paste0(name, ".png"))
  ggsave(f, plot, width = w, height = h, dpi = 110, bg = "white")
  cat(sprintf("  %-28s %s\n", basename(f), paste0(round(file.size(f)/1024), " KB")))
}

cat("generating domain figures\n")
save_fig("domain_a_profile",    ae_top_terms(d, n = 14))
save_fig("domain_b_severe",     ae_top_terms(d, n = 14, grade_min = 3))
save_fig("domain_c_dose",       ae_top_terms(d, n = 12, by_dose = TRUE), w = 10, h = 5.8)
save_fig("domain_d_timing",     ae_grade_by_cycle(d, terms = "Diarrhea", max_cycle = 6))
save_fig("domain_e_duration",   ae_heatmap(d, terms = "Diarrhea", max_cycle = 8), h = 6)
save_fig("domain_f_treatment",  ae_swimmer(d, dose_state = TRUE), w = 10, h = 6.6)
save_fig("domain_h_individual", ae_heatmap(d, max_cycle = 10), w = 10, h = 6.6)
save_fig("domain_i_cumulative", ae_burden(d, style = "dots", top_metric = "g3plus"), h = 6)
cat("done\n")
