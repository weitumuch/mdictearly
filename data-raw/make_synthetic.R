# ─────────────────────────────────────────────────────────────────────────────
# Generate the synthetic example dataset shipped with mdictearly.
#
# Fully synthetic — NOT derived from any real trial. Structured to exercise
# every figure in the toolkit: dose-response in incidence and severity, cycle
# timing, AE durations, dose modifications, and treatment durations.
#
# Run with:  source("data-raw/make_synthetic.R")
# ─────────────────────────────────────────────────────────────────────────────
set.seed(226)

dose_levels <- c("DL1", "DL2", "DL3", "DL4", "DL5", "DL6")
n_per_dl    <- c(DL1 = 16, DL2 = 22, DL3 = 24, DL4 = 22, DL5 = 20, DL6 = 18)

# AE catalogue: term -> (system organ class, baseline probability, dose slope)
catalogue <- tibble::tribble(
  ~ae_term,                    ~soc,             ~p0,   ~slope, ~g3w,
  "Diarrhea",                  "Gastrointestinal", 0.30, 0.09,  0.20,
  "Colitis",                   "Gastrointestinal", 0.08, 0.05,  0.45,
  "Nausea",                    "Gastrointestinal", 0.35, 0.04,  0.06,
  "Vomiting",                  "Gastrointestinal", 0.20, 0.04,  0.08,
  "ALT increased",             "Hepatic",          0.15, 0.07,  0.35,
  "AST increased",             "Hepatic",          0.15, 0.07,  0.35,
  "Rash maculopapular",        "Skin",             0.25, 0.06,  0.15,
  "Pruritus",                  "Skin",             0.20, 0.03,  0.03,
  "Fatigue",                   "Constitutional",   0.45, 0.05,  0.10,
  "Anorexia",                  "Constitutional",   0.25, 0.03,  0.05,
  "Hypothyroidism",            "Endocrine",        0.10, 0.03,  0.05,
  "Anemia",                    "Hematologic",      0.20, 0.05,  0.18,
  "Platelet count decreased",  "Hematologic",      0.12, 0.06,  0.30,
  "Pneumonitis",               "Respiratory",      0.05, 0.04,  0.50
)

# ── Patients ──────────────────────────────────────────────────────────────────
pt_list <- list()
ae_list <- list()
pid <- 0

for (dl in dose_levels) {
  dl_idx <- match(dl, dose_levels)          # 1..6 escalation index
  for (k in seq_len(n_per_dl[[dl]])) {
    pid <- pid + 1
    id <- sprintf("PT%03d", pid)

    # Treatment duration: higher doses tolerated a bit less; heavy right tail.
    base_cycles <- rgamma(1, shape = 2.2, scale = 3.0)
    dl_penalty  <- 1 - 0.05 * (dl_idx - 1)
    n_cycles    <- max(1, round(base_cycles * dl_penalty))
    # A few long survivors
    if (runif(1) < 0.06) n_cycles <- n_cycles + rpois(1, 12)
    trt_duration_day <- n_cycles * 21 + sample(-3:3, 1)

    pt_list[[id]] <- data.frame(
      id = id, dose_level = dl,
      n_cycles = n_cycles,
      trt_duration_day = trt_duration_day,
      stringsAsFactors = FALSE
    )

    # ── AEs for this patient ────────────────────────────────────────────────
    for (r in seq_len(nrow(catalogue))) {
      cat_r <- catalogue[r, ]
      p_any <- min(0.92, cat_r$p0 + cat_r$slope * (dl_idx - 1))
      if (runif(1) > p_any) next

      # Number of episodes of this term (recurrence)
      n_ep <- 1 + rpois(1, 0.25 + 0.05 * (dl_idx - 1))
      for (ep in seq_len(n_ep)) {
        # Onset: mostly early cycles, some later
        onset_cycle <- min(n_cycles, 1 + rgeom(1, 0.45))
        onset_day   <- (onset_cycle - 1) * 21 + sample(1:20, 1)
        if (onset_day > trt_duration_day) next

        # Grade: dose-dependent severity
        g3_prob <- min(0.85, cat_r$g3w + 0.04 * (dl_idx - 1))
        grade <- if (runif(1) < g3_prob) {
          sample(c(3, 4), 1, prob = c(0.82, 0.18))
        } else {
          sample(c(1, 2), 1, prob = c(0.55, 0.45))
        }

        # Duration: higher grade lasts longer
        dur <- round(rgamma(1, shape = 1.4, scale = 6 + 4 * grade))
        resolve_day <- min(onset_day + dur, trt_duration_day + 5)

        # Relatedness: immune-type terms more often related
        related <- runif(1) < ifelse(cat_r$soc %in%
                     c("Gastrointestinal","Hepatic","Skin","Endocrine","Respiratory"),
                     0.75, 0.45)

        # Dose modification: driven by grade>=3 & relatedness, dose-dependent
        mod_type <- "none"
        if (grade >= 3 && related) {
          pmod <- 0.35 + 0.06 * (dl_idx - 1)
          if (runif(1) < pmod) {
            mod_type <- if (grade == 4 || runif(1) < 0.35) "reduction" else "interruption"
          }
        }
        # Rare discontinuation for grade 4 late
        if (grade == 4 && related && runif(1) < 0.12) mod_type <- "discontinuation"

        ae_list[[length(ae_list) + 1]] <- data.frame(
          id = id, dose_level = dl,
          ae_term = cat_r$ae_term, soc = cat_r$soc,
          grade = grade, cycle = onset_cycle,
          onset_day = onset_day, resolve_day = resolve_day,
          related = related, mod_type = mod_type,
          stringsAsFactors = FALSE
        )
      }
    }
  }
}

pt <- do.call(rbind, pt_list); rownames(pt) <- NULL
ae <- do.call(rbind, ae_list); rownames(ae) <- NULL

# Order
ae <- ae[order(ae$dose_level, ae$id, ae$onset_day), ]
rownames(ae) <- NULL

ae_example <- list(ae = ae, pt = pt)

cat(sprintf("Synthetic data: %d patients, %d AE records\n",
            nrow(pt), nrow(ae)))
print(table(ae$grade))
print(tapply(ae$grade, ae$dose_level, function(g) mean(g >= 3)))

# Save into the package
save(ae_example, file = "data/ae_example.rda", compress = "xz")
cat("Saved data/ae_example.rda\n")

# ---------------------------------------------------------------------------
# Adjudicated flags. These are supplied with trial data, never derived -
# TEAE in particular cannot be recovered from onset dates, because the
# standard definition also covers a pre-existing condition that worsened on
# treatment. Reproduced here so the bundled example exercises the columns.
# ---------------------------------------------------------------------------
ae$teae <- TRUE   # this generator emits on-treatment events only

set.seed(226)
ae$dlt <- FALSE
.target <- c(DL1 = 0, DL2 = 1, DL3 = 2, DL4 = 3, DL5 = 5, DL6 = 7)
.elig <- which(ae$grade >= 3 & ae$cycle == 1)
for (.dl in names(.target)) {
  .cand <- .elig[ae$dose_level[.elig] == .dl]
  if (.target[[.dl]] > 0 && length(.cand))
    ae$dlt[sample(.cand, min(.target[[.dl]], length(.cand)))] <- TRUE
}
rm(.target, .elig, .dl, .cand)
