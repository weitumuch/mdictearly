# ─────────────────────────────────────────────────────────────────────────────
# The mdictearly data contract
#
# Every figure consumes a validated `ae_data` object built by as_ae_data().
# The object bundles two tidy tables in a small standard schema:
#
#   $ae  – one row per AE record
#   $pt  – one row per patient
#
# Researchers map their own column names to the schema ONCE; downstream figures
# never touch raw column names again.
# ─────────────────────────────────────────────────────────────────────────────

#' The mdictearly standard schema
#'
#' A reference describing every column the toolkit understands. Only the four
#' *core* AE columns are mandatory; optional columns unlock additional figures.
#'
#' @format A data frame with one row per schema column.
#' \describe{
#'   \item{table}{`"ae"` (AE-level) or `"pt"` (patient-level).}
#'   \item{column}{Canonical column name used internally.}
#'   \item{required}{Whether the column is mandatory.}
#'   \item{unlocks}{Which figures the column enables.}
#'   \item{description}{Human description of the field.}
#' }
#' @seealso [as_ae_data()]
#' @export
ae_schema <- function() {
  tibble_or_df(
    table = c("ae","ae","ae","ae","ae","ae","ae","ae","ae","ae","ae","ae",
              "pt","pt","pt","pt"),
    column = c("id","dose_level","ae_term","grade","soc","related","teae",
               "dlt","cycle","onset_day","resolve_day","mod_type",
               "id","dose_level","n_cycles","trt_duration_day"),
    required = c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE,
                 FALSE, FALSE, FALSE, FALSE,
                 TRUE, TRUE, FALSE, FALSE),
    unlocks = c("all","all","all","all",
                "pool by category (SOC)",
                "AE population: treatment-related",
                "AE population: treatment-emergent",
                "DLT counts by dose level",
                "grade_by_cycle, heatmap, sustainability",
                "burden, swimmer",
                "burden",
                "dose_fate, sustainability, swimmer",
                "all","all",
                "sustainability",
                "swimmer"),
    description = c(
      "Patient identifier",
      "Dose level, ascending (e.g. DL1 < DL2 ...)",
      "AE term (CTCAE preferred term or grouping)",
      "CTCAE grade, integer 1-5",
      "CTCAE category / system organ class (for pooling by category)",
      "Treatment-related, as the trial adjudicated it (AEREL). Not derived.",
      "Treatment-emergent, as the trial adjudicated it (TRTEMFL). Not derived.",
      "Adjudicated as a dose-limiting toxicity. Not derived.",
      "Treatment cycle number the AE occurred in",
      "Days from treatment start to AE onset",
      "Days from treatment start to AE resolution",
      "Dose action triggered: none/reduction/interruption/discontinuation",
      "Patient identifier (matches ae$id)",
      "Dose level (matches ae$dose_level)",
      "Number of cycles the patient received",
      "Days the patient remained on treatment"
    )
  )
}

#' Build a validated mdictearly dataset from your own data
#'
#' Maps your trial data to the mdictearly standard schema. Supply an AE-level data
#' frame (one row per AE) and, optionally, a patient-level data frame (one row
#' per patient). Column arguments name *your* columns; defaults assume you have
#' already used the canonical names.
#'
#' If `pt` is omitted, a minimal patient table is derived from the AE data.
#'
#' @param ae AE-level data frame (one row per adverse-event record).
#' @param pt Optional patient-level data frame (one row per patient). If `NULL`,
#'   derived from `ae`.
#' @param id,dose_level,ae_term,grade Column names in `ae` for the four core
#'   fields. `grade` must be coercible to integer 1-5.
#' @param soc,related,cycle,onset_day,resolve_day,mod_type Optional `ae` column
#'   names that unlock additional figures/groupings (see [ae_schema()]). `soc` is
#'   the CTCAE category / system organ class, used to pool AEs by category;
#'   `related` marks treatment-related AEs (logical, `Y`/`N`, or `1`/`0`) and
#'   enables `related_only`. Pass `NULL` to omit.
#' @param pt_id,pt_dose_level,n_cycles,trt_duration_day Column names in `pt`.
#'   Ignored when `pt` is `NULL`.
#' @param dose_levels Optional character vector giving the ascending order of
#'   dose levels. If `NULL`, natural sort order is used.
#' @param mod_levels Optional named list mapping your `mod_type` values to the
#'   four canonical actions, e.g.
#'   `list(reduction = "RD", interruption = "RI", discontinuation = "DC")`.
#'   Values not listed become `"none"`.
#'
#' @return An `ae_data` object: a list with `$ae`, `$pt`, and `$meta`.
#' @export
#' @examples
#' data(ae_example)
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' d
as_ae_data <- function(ae,
                       pt = NULL,
                       id = "id",
                       dose_level = "dose_level",
                       ae_term = "ae_term",
                       grade = "grade",
                       soc = "soc",
                       related = "related",
                       teae = "teae",
                       dlt = "dlt",
                       cycle = "cycle",
                       onset_day = "onset_day",
                       resolve_day = "resolve_day",
                       mod_type = "mod_type",
                       pt_id = "id",
                       pt_dose_level = "dose_level",
                       n_cycles = "n_cycles",
                       trt_duration_day = "trt_duration_day",
                       dose_levels = NULL,
                       mod_levels = NULL) {

  if (!is.data.frame(ae)) cli::cli_abort("{.arg ae} must be a data frame.")

  # ── Map core AE columns ────────────────────────────────────────────────────
  core <- list(id = id, dose_level = dose_level, ae_term = ae_term, grade = grade)
  miss <- vapply(core, function(cn) !cn %in% names(ae), logical(1))
  if (any(miss)) {
    cli::cli_abort(c(
      "Missing required AE column{?s}: {.val {unlist(core[miss])}}.",
      "i" = "Set the matching argument, e.g. {.code as_ae_data(ae, grade = \"GRADE\")}.",
      "i" = "See {.fn ae_schema} for the full list."
    ))
  }

  ae_std <- data.frame(
    id         = as.character(ae[[id]]),
    ae_term    = as.character(ae[[ae_term]]),
    grade      = suppressWarnings(as.integer(ae[[grade]])),
    stringsAsFactors = FALSE
  )
  ae_std$dose_level <- make_dose_factor(ae[[dose_level]], dose_levels)

  # ── Optional AE columns ────────────────────────────────────────────────────
  present <- character(0)
  add_opt <- function(std, arg, cn, transform = identity) {
    if (!is.null(cn) && cn %in% names(ae)) {
      ae_std[[std]] <<- transform(ae[[cn]])
      present <<- c(present, std)
    }
    invisible()
  }
  add_opt("soc",         soc,         soc,         as.character)
  # Adjudicated flags are INPUTS, never derived. TEAE in particular cannot be
  # recovered from onset dates: the standard definition also covers a
  # pre-existing condition that worsened after first dose, which needs a
  # baseline grade. Re-deriving would disagree with the trial's own AE table.
  add_opt("related",     related,     related,     as_flag)
  add_opt("teae",        teae,        teae,        as_flag)
  add_opt("dlt",         dlt,         dlt,         as_flag)
  add_opt("cycle",       cycle,       cycle,       function(x) suppressWarnings(as.integer(x)))
  add_opt("onset_day",   onset_day,   onset_day,   function(x) suppressWarnings(as.numeric(x)))
  add_opt("resolve_day", resolve_day, resolve_day, function(x) suppressWarnings(as.numeric(x)))
  if (!is.null(mod_type) && mod_type %in% names(ae)) {
    ae_std$mod_type <- canonical_mod(ae[[mod_type]], mod_levels)
    present <- c(present, "mod_type")
  }

  # Validate grade range
  bad_grade <- ae_std$grade[!is.na(ae_std$grade) & !(ae_std$grade %in% 0:5)]
  if (length(bad_grade)) {
    cli::cli_warn("{length(bad_grade)} grade value{?s} outside 0-5 were kept as-is.")
  }

  # ── Patient table ──────────────────────────────────────────────────────────
  if (is.null(pt)) {
    pt_std <- derive_pt(ae_std)
    pt_present <- character(0)
  } else {
    if (!pt_id %in% names(pt) || !pt_dose_level %in% names(pt)) {
      cli::cli_abort("{.arg pt} must contain {.val {pt_id}} and {.val {pt_dose_level}}.")
    }
    pt_std <- data.frame(
      id = as.character(pt[[pt_id]]),
      stringsAsFactors = FALSE
    )
    pt_std$dose_level <- make_dose_factor(pt[[pt_dose_level]],
                                          levels(ae_std$dose_level))
    pt_present <- character(0)
    if (!is.null(n_cycles) && n_cycles %in% names(pt)) {
      pt_std$n_cycles <- suppressWarnings(as.numeric(pt[[n_cycles]]))
      pt_present <- c(pt_present, "n_cycles")
    }
    if (!is.null(trt_duration_day) && trt_duration_day %in% names(pt)) {
      pt_std$trt_duration_day <- suppressWarnings(as.numeric(pt[[trt_duration_day]]))
      pt_present <- c(pt_present, "trt_duration_day")
    }
  }

  structure(
    list(
      ae = ae_std,
      pt = pt_std,
      meta = list(
        dose_levels = levels(ae_std$dose_level),
        ae_optional = present,
        pt_optional = pt_present,
        n_pt  = nrow(pt_std),
        n_ae  = nrow(ae_std)
      )
    ),
    class = "ae_data"
  )
}

#' @export
print.ae_data <- function(x, ...) {
  cli::cli_h1("mdictearly dataset")
  cli::cli_text("{x$meta$n_pt} patients | {x$meta$n_ae} AE records | {length(x$meta$dose_levels)} dose levels")
  cli::cli_text("Dose levels: {.val {x$meta$dose_levels}}")
  cli::cli_h3("Available figures")
  fig <- available_figures(x)
  for (nm in names(fig)) {
    mark <- if (fig[[nm]]) cli::col_green(cli::symbol$tick) else cli::col_red(cli::symbol$cross)
    cli::cli_text("{mark} {nm}")
  }
  if (!all(unlist(fig))) {
    cli::cli_alert_info("Add optional columns (see {.fn ae_schema}) to unlock the rest.")
  }
  invisible(x)
}

#' Which figures a dataset can currently produce
#' @param x An `ae_data` object.
#' @return A named logical vector.
#' @export
available_figures <- function(x) {
  stopifnot(inherits(x, "ae_data"))
  has <- function(col, tbl = "ae") col %in% names(x[[tbl]])
  c(
    ae_worst_grade   = TRUE,
    ae_top_terms     = TRUE,
    ae_term_summary  = TRUE,
    ae_cooccurrence  = TRUE,
    ae_pooled_split  = TRUE,
    ae_grade_by_cycle = has("cycle"),
    ae_burden        = has("onset_day") && has("resolve_day"),
    ae_heatmap       = has("cycle"),
    ae_dose_fate     = has("mod_type"),
    ae_sustainability = has("mod_type") && (has("cycle") || has("onset_day")),
    ae_swimmer       = has("onset_day")
  )
}

# ── internal helpers ─────────────────────────────────────────────────────────

make_dose_factor <- function(x, dose_levels = NULL) {
  x <- as.character(x)
  if (is.null(dose_levels)) {
    dose_levels <- mixed_sort(unique(x[!is.na(x)]))
  }
  factor(x, levels = dose_levels)
}

# Natural sort so "DL2" < "DL10" and "2a" < "2b" < "3".
mixed_sort <- function(x) {
  x[order(gsub("[0-9]", "", x),
          suppressWarnings(as.numeric(gsub("[^0-9.]", "", x))),
          x)]
}

canonical_mod <- function(x, mod_levels = NULL) {
  x <- as.character(x)
  if (is.null(mod_levels)) {
    # Assume already canonical; map common shorthands.
    lut <- c(RD = "reduction", RI = "interruption", DC = "discontinuation",
             reduction = "reduction", interruption = "interruption",
             discontinuation = "discontinuation", none = "none")
    out <- unname(lut[x])
    out[is.na(out)] <- "none"
  } else {
    out <- rep("none", length(x))
    for (canon in names(mod_levels)) {
      out[x %in% mod_levels[[canon]]] <- canon
    }
  }
  factor(out, levels = c("none", "interruption", "reduction", "discontinuation"))
}

derive_pt <- function(ae_std) {
  agg <- stats::aggregate(
    cbind(cyc = if ("cycle" %in% names(ae_std)) ae_std$cycle else NA_integer_) ~ id,
    data = transform(ae_std, cyc = if ("cycle" %in% names(ae_std)) ae_std$cycle else NA),
    FUN = function(z) max(z, na.rm = TRUE), na.action = stats::na.pass
  )
  dl <- ae_std[!duplicated(ae_std$id), c("id", "dose_level")]
  out <- merge(dl, agg, by = "id", all.x = TRUE)
  names(out)[names(out) == "cyc"] <- "n_cycles"
  out
}

# Use tibble if available for nicer printing, else base data.frame.
tibble_or_df <- function(...) {
  if (requireNamespace("tibble", quietly = TRUE)) {
    tibble::tibble(...)
  } else {
    data.frame(..., stringsAsFactors = FALSE)
  }
}
