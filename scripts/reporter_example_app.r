#!/usr/bin/env Rscript
# Interactive Shiny example demonstrating teal.reporter with a pre-loaded
# stress-test report, based on the report-manager vignette basic example.
#
# Switch between teal.reporter versions before running:
#   pak::pak("pharmaverse/teal.reporter")                              # base
#   pak::pak("pposiada/teal.reporter@perf/optimize-reporter-loading") # optimized
#
# Then run:
#   Rscript scripts/reporter_example_app.r

# --- version helpers ---------------------------------------------------------
library(uteals)

install_version <- function(version = c("base", "optimized")) {
  version <- match.arg(version)
  pkg <- switch(version,
    base      = "pharmaverse/teal.reporter",
    optimized = "pposiada/teal.reporter@perf/optimize-reporter-loading"
  )
  message(sprintf("Installing teal.reporter (%s) ...", version))
  pak::pak(pkg)
  message("Restart R and re-run the app after switching versions.")
}

current_version <- function() {
  desc <- tryCatch(utils::packageDescription("teal.reporter"), error = function(e) NULL)
  if (is.null(desc)) return("teal.reporter not installed")
  sprintf("teal.reporter %s (SHA: %s)", desc$Version, desc$RemoteSha %||% "local")
}

`%||%` <- function(x, y) if (is.null(x)) y else x

# --- setup -------------------------------------------------------------------

library(shiny)
library(teal.reporter)

report_dir <- file.path("reports", "stress_test_report")

ver <- current_version()
message("Running with: ", ver)

# --- basic example app (from report-manager vignette) ------------------------

app <- teal::init(
  data = teal.data::teal_data(IRIS = iris),
  modules = teal::modules(
    teal::example_module(),
    uteals::tm_report_manager()
  )
)

if (interactive()) {
  shinyApp(app$ui, app$server)
}
