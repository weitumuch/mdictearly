# mdictearly <img src="man/figures/domain_a_profile.png" align="right" width="200" alt="" />

**Toxicity reporting for early-phase oncology trials, organised by information domain**

Built for the MDICT *"Beyond CTCAE"* initiative. The organising unit is not the
figure but the **information domain**: a statement of what a toxicity report
must convey. A domain can be satisfied by more than one figure, and the right
figure depends on the trial.

You map your trial data to a small standard schema **once**. A bundled Shiny
app gives you every domain with no code, alongside the numbers behind each
figure and the R to reproduce it.

---

## Why

The standard worst-grade CTCAE table tells you *how often* each toxicity
occurred. It cannot tell you *when* it emerged, *how long* it lasted, *whether*
it recurred, or *what it did to the dose* — the questions that actually drive
dose-escalation and RP2D decisions for modern agents (ADCs, bispecifics,
targeted therapies) whose toxicities are often cumulative and late-emerging.

The temptation is to answer this with a fixed list of mandatory figures. That
fails for two reasons: it freezes practice around today's drawing conventions,
and it says nothing about trials whose data cannot support a given figure.

So `mdictearly` states the **information** a report must convey, domain by
domain, and then offers figures that convey it. Each domain names the data it
needs - because a figure can only be required if the data beneath it are
collected.

## Install

```r
# install.packages("remotes")
remotes::install_github("weitumuch/mdictearly")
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

One tab per information domain. Within a tab you choose *how* to convey it, and
each domain gives you three things side by side:

- **Figure** - interactive, with tooltips, downloadable as PNG
- **The numbers behind it** - the values plotted, downloadable as CSV, so the
  figure and any table you publish always agree
- **R code** - the exact call that produced what you are looking at, reflecting
  the current settings

A sidebar sets the AEs of interest (all terms, chosen terms, a CTCAE category,
or the irAE preset), the dose levels, and the appearance - including a
colour-blind-safe grade palette and a print greyscale.

The hosted version at <https://weitumuch.github.io/mdictearly/> runs the
synthetic trial only, with upload disabled. To use your own trial data, install
the package and run it locally, so no patient data leaves your institution.

## The nine information domains

Each row is something a toxicity report should convey. The figure is one way to
convey it, not the only way.

| | Domain | What it must convey | This toolkit | Needs |
|---|---|---|---|---|
| **A** | The toxicity profile | What occurred, how often, how severe | `ae_top_terms()`, `ae_worst_grade()` | core |
| **B** | Severe but rare | Every term reaching Grade 3+, however few patients | `ae_top_terms(grade_min = 3)` | core |
| **C** | Dose-toxicity relationship | Whether toxicity rises with dose, in rate or severity | `ae_top_terms(by_dose = TRUE)` | core |
| **D** | When toxicity emerges | Early and self-limiting, or late, delayed, cumulative | `ae_grade_by_cycle()` | `cycle` |
| **E** | Duration and recurrence | How long it lasts, whether it resolves, whether it returns | `ae_heatmap(terms = ...)`, `ae_term_summary()` | `cycle`, `onset_day`, `resolve_day` |
| **F** | Impact on delivered treatment | Reductions, interruptions, and their timing | `ae_swimmer()`, `ae_dose_fate()` | `mod_type` |
| **G** | How much dose was delivered | Delivered over intended dose | *no figure - see below* | dosing records |
| **H** | The individual patient's course | What happened to individuals, not group averages | `ae_heatmap()` | `cycle` |
| **I** | Cumulative toxicity experience | Total burden across the whole treatment period | `ae_burden()` | `onset_day`, `resolve_day` |

**Core columns** (always required): `id`, `dose_level`, `ae_term`, `grade`.

**Domain G has no figure here, and that is the point.** Relative dose intensity
needs one row per administration - patient, date, dose given - alongside each
patient's assigned starting dose. Most trials do not collect it in analysable
form. A domain the data cannot support is a finding about the data, not a gap
in the toolkit.

### The domains, illustrated

All figures below use the bundled synthetic trial (122 patients, 6 dose levels).

| A - The toxicity profile | B - Severe but rare |
|---|---|
| ![](man/figures/domain_a_profile.png) | ![](man/figures/domain_b_severe.png) |
| What occurred, how often, how severe. | Terms a top-N ranking hides: rare, but Grade 3+. |

| C - Dose-toxicity relationship | D - When toxicity emerges |
|---|---|
| ![](man/figures/domain_c_dose.png) | ![](man/figures/domain_d_timing.png) |
| Same rows, same order, split by dose level. | Denominator held at enrolled N, so late cycles are not inflated by drop-out. |

| E - Duration and recurrence | F - Impact on delivered treatment |
|---|---|
| ![](man/figures/domain_e_duration.png) | ![](man/figures/domain_f_treatment.png) |
| One term, per patient, cycle by cycle. | Reductions and interruptions against time on treatment. |

| H - The individual patient's course | I - Cumulative toxicity experience |
|---|---|
| ![](man/figures/domain_h_individual.png) | ![](man/figures/domain_i_cumulative.png) |
| One row per patient; no identifiers shown. | Duration-weighted. Grade 5 is excluded - death has no duration. |

### Function reference

Every figure function takes the same pooling arguments (`terms`, `soc`,
`preset`, `related_only`), so any domain can be narrowed to a chosen set of
toxicities.

| Function | Answers | Needs (beyond core) |
|---|---|---|
| `ae_top_terms()` | Which AEs, ranked, by grade, optionally by dose | - |
| `ae_worst_grade()` | How common and severe, by dose | - |
| `ae_term_summary()` | Per term: frequency, %G>=3, duration, recurrence, onset | `onset_day`, `resolve_day` |
| `ae_cooccurrence()` | Which AEs occur together in the same patients | - |
| `ae_pooled_split()` | Does splitting CTCAE terms hide the syndrome? | a term grouping |
| `ae_grade_by_cycle()` | When does toxicity emerge? | `cycle` |
| `ae_burden()` | Transient or prolonged? | `onset_day`, `resolve_day` |
| `ae_heatmap()` | Who was affected, when, how much | `cycle` (+ `n_cycles`) |
| `ae_dose_fate()` | What toxicity did to the dose | `mod_type` |
| `ae_sustainability()` | How long patients stay on full dose | `mod_type` + timing |
| `ae_swimmer()` | Per-patient timeline of events and dose changes | `onset_day`, `mod_type`, duration |

## Design principles

1. **Domains, not figures** — the standard states what must be conveyed; the figure is a means, and more than one may serve.
2. **Time is not optional** — most figures show the cycle/day axis the table drops.
3. **Denominator transparency** — incidence uses *enrolled-at-dose-level*; it's stated on the figure.
4. **Dose-level linkage** — all primary figures stratify by dose.
5. **Feasibility** — every domain names the data it needs, and a domain the data cannot support is reported as such rather than quietly dropped.

## Privacy note

`ae_heatmap()` and `ae_swimmer()` are **individual-level**. For public tools or
publication, randomise row order within dose level, apply a small-N threshold,
or use synthetic data (as this package ships). The bundled `ae_example` data is
fully synthetic — not from any real trial.

## Distribution

- **R users** → `remotes::install_github("weitumuch/mdictearly")`, then call functions.
- **No-code users** → `mdictearly::run_app()`, or host the app on shinyapps.io.
- **Rebuild the web version** → `deploy/build_wasm.sh`, then
  [shinylive](https://posit-dev.github.io/r-shinylive/) export; GitHub Actions does
  this on every push.
- **Non-R members** → the guidelines document (`vignette("guidelines")`).

## License

MIT © 2026 MDICT Working Group A.
