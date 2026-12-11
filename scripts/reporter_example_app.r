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

# --- pre-load report (measures from_report_dir performance) ------------------

reporter <- Reporter$new()

if (dir.exists(report_dir)) {
  message("Loading stress-test report from: ", report_dir)
  t0 <- proc.time()[["elapsed"]]
  reporter$from_report_dir(report_dir)
  load_time <- proc.time()[["elapsed"]] - t0
  message(sprintf("Loaded %d cards in %.3f s", length(reporter$get_cards()), load_time))
} else {
  message(
    "No stress-test report found at '", report_dir, "'.\n",
    "Generate it with:\n",
    "  Rscript /home/pposiada/teal-modules-clinical-jnj/uteals/scripts/create_big_report.r\n",
    "Running with an empty reporter."
  )
  load_time <- NA_real_
}

# --- basic example app (from report-manager vignette) ------------------------

ui <- fluidPage(
  titlePanel(paste("teal.reporter example —", ver)),
  fluidRow(
    column(12,
      tags$p(
        if (is.na(load_time)) {
          "No pre-loaded report. Add cards via the reporter below."
        } else {
          sprintf(
            "Pre-loaded stress-test report: %d cards loaded in %.3f s.",
            length(reporter$get_cards()), load_time
          )
        }
      )
    )
  ),
  reporter_previewer_ui("previewer")
)

server <- function(input, output, session) {
  reporter_previewer_srv("previewer", reporter = reporter)
}

shinyApp(ui, server)
