#' Figure 10 - AE co-occurrence
#'
#' **Clinical question:** Do particular toxicities travel together - does a
#' patient with one AE tend to have another? Useful for spotting syndromes
#' (e.g. transaminitis with pneumonitis) that the pooled figures assume rather
#' than reveal.
#'
#' **Reads as.** A term-by-term heatmap over the most frequent terms; each cell
#' is how often the two co-occur in the same patient. The default metric is the
#' Jaccard index (patients with both / patients with either), which is 0 when two
#' AEs never share a patient and 1 when they always do. The diagonal is blank.
#'
#' @param x An `ae_data` object.
#' @param n Number of top terms (by frequency) to include. Default 12.
#' @param metric Co-occurrence measure: `"jaccard"` (both/either, symmetric),
#'   `"patients"` (raw count of patients with both), or `"conditional"`
#'   (P(row | column) = both/column-total, asymmetric). Default `"jaccard"`.
#' @param grade_min Only count AEs at or above this grade. Default 1.
#' @param soc,preset Restrict the term universe to a category / preset.
#' @param related_only Restrict to treatment-related AEs. Default `FALSE`.
#' @return A ggplot object.
#' @export
#' @examples
#' d <- as_ae_data(ae_example$ae, ae_example$pt)
#' ae_cooccurrence(d, n = 10)
#' ae_cooccurrence(d, metric = "conditional")
ae_cooccurrence <- function(x, n = 12,
                            metric = c("jaccard", "patients", "conditional"),
                            grade_min = 1, soc = NULL, preset = NULL,
                            related_only = FALSE) {
  require_cols(x, c("id", "dose_level", "ae_term", "grade"), "ae_cooccurrence")
  metric <- match.arg(metric)
  terms <- pick_terms(x, NULL, soc, preset)

  ae <- maybe_related(x$ae, related_only)
  if (!is.null(terms)) ae <- ae[ae$ae_term %in% terms, , drop = FALSE]
  ae <- ae[!is.na(ae$grade) & ae$grade >= grade_min, , drop = FALSE]

  inc <- unique(ae[, c("id", "ae_term")])
  freq <- sort(table(inc$ae_term), decreasing = TRUE)
  top <- names(utils::head(freq, n))
  inc <- inc[inc$ae_term %in% top, , drop = FALSE]
  if (nrow(inc) < 2 || length(top) < 2) {
    cli::cli_abort("Not enough co-occurring terms to build a matrix.")
  }

  # patient x term incidence matrix
  m <- table(inc$id, factor(inc$ae_term, levels = top))
  m <- (m > 0) * 1L
  co <- crossprod(m)             # both[i,j] = patients with term i AND term j
  ni <- diag(co)                 # patients with term i

  val <- switch(metric,
    patients    = co,
    jaccard     = co / (outer(ni, ni, "+") - co),
    conditional = sweep(co, 2, ni, "/"))   # P(row | col)
  diag(val) <- NA

  ord <- names(sort(ni, decreasing = TRUE))
  long <- as.data.frame(as.table(val), stringsAsFactors = FALSE)
  names(long) <- c("term_a", "term_b", "value")
  long$term_a <- factor(long$term_a, levels = rev(ord))
  long$term_b <- factor(long$term_b, levels = ord)

  lab_fun <- if (metric == "patients")
    function(v) ifelse(is.na(v), "", as.character(round(v))) else
    function(v) ifelse(is.na(v), "", sprintf("%.2f", v))

  legend_name <- switch(metric,
    patients = "Patients\nwith both",
    jaccard = "Jaccard\n(both/either)",
    conditional = "P(row | col)")

  sub <- switch(metric,
    patients = "Cell = number of patients with both AEs",
    jaccard = "Cell = Jaccard index: patients with both / patients with either",
    conditional = "Cell = among patients with the column AE, fraction who also had the row AE")

  ggplot2::ggplot(long, ggplot2::aes(x = term_b, y = term_a, fill = value)) +
    ggplot2::geom_tile(colour = "white", linewidth = 0.5) +
    ggplot2::geom_text(ggplot2::aes(label = lab_fun(value)), size = 2.8,
                       colour = "grey15") +
    ggplot2::scale_fill_gradient(low = "#f7fbff", high = "#08519c",
                                 na.value = "grey92", name = legend_name) +
    ggplot2::labs(
      title = paste0("AE co-occurrence (top ", length(top), " terms)"),
      subtitle = paste0(selection_label(NULL, soc, preset), " | ", sub),
      x = NULL, y = NULL) +
    theme_mdictearly() +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1),
                   panel.grid = ggplot2::element_blank())
}
