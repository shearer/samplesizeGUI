#' Launch the Sample Size Calculator
#'
#' Opens an interactive Shiny application for computing sample sizes for
#' t-tests and the Wilcoxon-Mann-Whitney test with ordered categorical
#' responses.
#'
#' @param ... Additional arguments passed to \code{\link[shiny]{runApp}},
#'   e.g. \code{port}, \code{launch.browser}.
#'
#' @return Called for its side effect. Does not return a meaningful value.
#'
#' @examples
#' if (interactive()) {
#'   run_app()
#' }
#'
#' @importFrom shiny runApp
#' @export
run_app <- function(...) {
  app_dir <- system.file("app", package = "samplesizeGUI")
  if (app_dir == "") {
    stop("Could not find the app directory. Try re-installing 'samplesizeGUI'.")
  }
  shiny::runApp(app_dir, ...)
}
