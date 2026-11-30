#' Launch the mdictearly Shiny app
#'
#' Opens an interactive app for building every figure with no code: use the
#' bundled synthetic data or upload your own AE and patient CSV files, map your
#' columns to the schema, then explore each figure and download publication-ready
#' versions.
#'
#' @param launch.browser Open in the system browser. Default `TRUE`.
#' @param ... Passed to [shiny::runApp()].
#' @return Runs the app (does not return).
#' @export
run_app <- function(launch.browser = TRUE, ...) {
  for (pkg in c("shiny", "DT")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      cli::cli_abort(c(
        "Package {.pkg {pkg}} is required to run the app.",
        "i" = 'Install it with {.code install.packages("{pkg}")}.'))
    }
  }
  app_dir <- system.file("shiny", package = "mdictearly")
  if (app_dir == "" || !file.exists(file.path(app_dir, "app.R"))) {
    # Dev mode (load_all): fall back to the source tree.
    alt <- file.path("inst", "shiny")
    if (file.exists(file.path(alt, "app.R"))) app_dir <- alt
  }
  if (app_dir == "") cli::cli_abort("Could not locate the bundled Shiny app.")
  shiny::runApp(app_dir, launch.browser = launch.browser, ...)
}
