#' Shared ggplot2 theme for mdictearly figures
#'
#' A clean, presentation-ready theme used by all package figures. You can
#' override any element by adding further [ggplot2::theme()] calls to the
#' returned plot.
#'
#' @param base_size Base font size in points. Default 13.
#' @return A ggplot2 theme object.
#' @export
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) + geom_point() + theme_mdictearly()
theme_mdictearly <- function(base_size = 13) {
  ggplot2::theme_classic(base_size = base_size) +
    ggplot2::theme(
      plot.title      = ggplot2::element_text(face = "bold", size = base_size + 2),
      plot.subtitle   = ggplot2::element_text(colour = "grey40",
                                              size = base_size - 3,
                                              lineheight = 1.2),
      legend.position = "right",
      strip.background = ggplot2::element_rect(fill = "#e8e8e8", colour = NA),
      strip.text      = ggplot2::element_text(face = "bold")
    )
}

#' CTCAE grade colour palette
#'
#' Sequential, colour-blind-aware palette keyed to clinical severity labels.
#' Grade 0 ("None") and an "Off treatment" state are included for heatmaps.
#'
#' @param labels Which naming scheme to return: `"clinical"` (Mild/Moderate/...)
#'   or `"grade"` (Grade 1/2/...).
#' @return A named character vector of hex colours.
#' @export
grade_palette <- function(labels = c("clinical", "grade")) {
  labels <- match.arg(labels)
  clinical <- c(
    "Off treatment"         = "#c6d9e8",
    "None"                  = "#f7f7f7",
    "Mild (G1)"             = "#fee8c8",
    "Moderate (G2)"         = "#fdbb84",
    "Severe (G3)"           = "#e34a33",
    "Life-threatening (G4)" = "#b30000",
    "Death (G5)"            = "#7a0019"
  )
  if (labels == "clinical") return(clinical)
  stats::setNames(unname(clinical),
                  c("Off treatment", "Grade 0", paste("Grade", 1:5)))
}

#' Dose-level colour palette
#'
#' Returns a named colour vector for a supplied set of ordered dose levels,
#' interpolating a blue-to-brown ramp so escalation reads left-to-right.
#'
#' @param levels Character vector of dose-level labels in ascending order.
#' @return A named character vector of hex colours.
#' @export
#' @examples
#' dose_palette(c("DL1", "DL2", "DL3", "DL4"))
dose_palette <- function(levels) {
  ramp <- grDevices::colorRampPalette(
    c("#377eb8", "#4daf4a", "#984ea3", "#ff7f00", "#e41a1c", "#a65628")
  )
  stats::setNames(ramp(length(levels)), levels)
}

## Internal: map a numeric grade to a clinical label factor.
grade_to_label <- function(g, include_zero = TRUE) {
  lab <- c("0" = "None", "1" = "Mild (G1)", "2" = "Moderate (G2)",
           "3" = "Severe (G3)", "4" = "Life-threatening (G4)",
           "5" = "Death (G5)")
  out <- unname(lab[as.character(g)])
  lv <- if (include_zero) unname(lab) else unname(lab)[-1]
  factor(out, levels = lv)
}
