# mdictearly <img src="man/figures/f1_worst_grade.png" align="right" width="200" alt="" />

**Adverse Event Visualization Toolkit for Early-Phase Oncology Trials**

A small, opinionated set of figures for reporting adverse events (AEs) in
Phase I / early-phase oncology trials — built for the MDICT *"Beyond CTCAE"*
initiative. Each figure answers **one distinct clinical question** that the
conventional worst-grade CTCAE table cannot.

You map your trial data to a small standard schema **once**, then call one
function per figure. A bundled Shiny app gives the same figures with no code.

---

## Why

The standard worst-grade CTCAE table tells you *how often* each toxicity
occurred. It cannot tell you *when* it emerged, *how long* it lasted, *whether*
it recurred, or *what it did to the dose* — the questions that actually drive
dose-escalation and RP2D decisions for modern agents (ADCs, bispecifics,
targeted therapies) whose toxicities are often cumulative and late-emerging.

`mdictearly` is a menu of **purpose-built** figures, each tied to a question, a
required data set, and the pitfall it avoids.

## Install

```r
# install.packages("remotes")
remotes::install_github("mdict/mdictearly")
```

## Quick start

```r
library(mdictearly)

# 1. Map your data to the schema (once). The bundled example is pre-mapped:
d <- as_ae_data(ae_example$ae, ae_example$pt)
d
#> -- mdictearly dataset --
#> 122 patients | 796 AE records | 6 dose levels
#> -- Available figures --
#> v ae_worst_grade   v ae_grade_by_cycle   v ae_heatmap  ...

# 2. Call any figure:
ae_worst_grade(d)
ae_swimmer(d, dose_levels = "DL6", label = "grade4")

# Pool AEs three ways — explicit terms, CTCAE category, or the irAE preset:
ae_worst_grade(d, terms = c("Diarrhea", "Colitis"))
ae_worst_grade(d, soc = "Gastrointestinal")
ae_worst_grade(d, preset = "irae")

# The numbers behind any figure (same selection):
ae_summary(d, soc = "Gastrointestinal")
```

Mapping *your* columns is just naming them:

```r
d <- as_ae_data(
  ae = my_ae_table,
  pt = my_patient_table,
  id          = "USUBJID",
  dose_level  = "DOSELVL",
  ae_term     = "AEDECOD",
  grade       = "AETOXGR",
  cycle       = "AECYCLE",
  onset_day   = "AESTDY",
  resolve_day = "AEENDY",
  mod_type    = "AEACN",         # your dose-action column
  mod_levels  = list(reduction = "DOSE REDUCED",
                     interruption = "DRUG INTERRUPTED",
                     discontinuation = "DRUG WITHDRAWN")
)
```

`as_ae_data()` tells you exactly which figures your data unlocks and which
columns to add for the rest. Run `available_figures(d)` any time.

## No-code app

```r
mdictearly::run_app()
```

Use the bundled synthetic data or upload your own AE/patient CSVs, map columns
in the sidebar, explore every figure, and download publication-ready PNGs.

## The figures

**Term-level** — for comparing individual AEs (discovery: *"what are the top AEs at this dose?"*):

| Function | Clinical question | Needs (beyond core) |
|---|---|---|
| `ae_top_terms()` | What are the most frequent AEs, ranked? | — |
| `ae_term_summary()` | Per term: frequency, %G≥3, duration, recurrence, onset | — (duration needs onset/resolve) |
| `ae_cooccurrence()` | Which AEs occur together in the same patients? | — |

**Group-level** — for a pre-chosen set/syndrome of AEs:

| Function | Clinical question | Needs (beyond core) |
|---|---|---|
| `ae_worst_grade()` | How common & severe, by dose? | — |
| `ae_pooled_split()` | Does splitting CTCAE terms hide the syndrome? | a term grouping |
| `ae_grade_by_cycle()` | *When* does toxicity emerge? | `cycle` |
| `ae_burden()` | Transient vs. prolonged toxicity? | `onset_day`, `resolve_day` |
| `ae_heatmap()` | Who was affected, when, how much? | `cycle` (+ `n_cycles`) |
| `ae_dose_fate()` | What did toxicity do to the dose? | `mod_type` |
| `ae_sustainability()` | How long do patients stay on full dose? | `mod_type` + timing |
| `ae_swimmer()` | Per-patient timeline of events & dose changes | `onset_day`, `mod_type`, duration |

**Core columns** (always required): `id`, `dose_level`, `ae_term`, `grade`.

### Gallery

| Top AEs (ranked) | Co-occurrence | Worst grade |
|---|---|---|
| ![](man/figures/f9_top_terms.png) | ![](man/figures/f10_cooccurrence.png) | ![](man/figures/f1_worst_grade.png) |

| By cycle | Heatmap | Dose fate |
|---|---|---|
| ![](man/figures/f3_grade_by_cycle.png) | ![](man/figures/f5_heatmap.png) | ![](man/figures/f6_dose_fate.png) |

| Sustainability | Swimmer (focused) | |
|---|---|---|
| ![](man/figures/f7_sustainability.png) | ![](man/figures/f8b_swimmer_focus.png) | |

## Design principles

1. **Purpose-driven** — every figure answers a stated question.
2. **Time is not optional** — most figures show the cycle/day axis the table drops.
3. **Denominator transparency** — incidence uses *enrolled-at-dose-level*; it's stated on the figure.
4. **Dose-level linkage** — all primary figures stratify by dose.
5. **Feasibility** — the whole set runs on data every CTCAE-graded trial already holds.

## Privacy note

`ae_heatmap()` and `ae_swimmer()` are **individual-level**. For public tools or
publication, randomise row order within dose level, apply a small-N threshold,
or use synthetic data (as this package ships). The bundled `ae_example` data is
fully synthetic — not from any real trial.

## Distribution

- **R users** → `remotes::install_github("mdict/mdictearly")`, then call functions.
- **No-code users** → `mdictearly::run_app()`, or host the app on shinyapps.io.
- **Zero-install web** → export the app to static HTML with
  [shinylive](https://posit-dev.github.io/r-shinylive/) and serve from GitHub Pages.
- **Non-R members** → the guidelines document (`vignette("guidelines")`).

## License

MIT © 2026 MDICT Working Group A.
