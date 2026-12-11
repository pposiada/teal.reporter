library(shiny)
library(bslib)
library(ggplot2)
library(teal)
library(teal.data)
library(teal.reporter) # or pkgload::load_all()

make_df <- function(nrow, ncol) {
  cols <- lapply(seq_len(ncol), function(j) {
    if (j %% 3 == 1) {
      sprintf("val_%05d_%d", seq_len(nrow), j)
    } else if (j %% 3 == 2) {
      round(sin(seq_len(nrow) + j) * 100, 3)
    } else {
      seq_len(nrow) + j
    }
  })
  names(cols) <- sprintf("col_%02d", seq_len(ncol))
  as.data.frame(cols, stringsAsFactors = FALSE)
}

# Write a valid Report.json + .rds folder directly so fixture creation is fast on `main` too
build_report_dir <- function(preset, root_dir) {
  out_dir <- file.path(root_dir, preset)
  if (file.exists(file.path(out_dir, "Report.json"))) return(out_dir)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  base_plot <- ggplot(mtcars, aes(x = wt, y = mpg)) + geom_point()

  cards <- switch(
    preset,
    moderate_50 = {
      df <- make_df(30, 8)
      lapply(seq_len(50), function(i) {
        card <- teal_card(
          sprintf("## Analysis Card %d", i),
          sprintf("Summary paragraph for card %d.", i),
          code_chunk(sprintf("head(df_%d)", i), lang = "R"),
          base_plot,
          df
        )
        metadata(card, "title") <- sprintf("Card %02d", i)
        card
      })
    },
    large_tables_10 = {
      df <- make_df(500, 12)
      lapply(seq_len(10), function(i) {
        card <- teal_card(
          sprintf("## Large Table Card %d", i),
          "Clinical listing summary.",
          base_plot,
          df
        )
        metadata(card, "title") <- sprintf("Large Table %02d", i)
        card
      })
    },
    huge_1 = {
      card <- teal_card(
        "## Huge Listing Card",
        "Contains 25,000 rows x 15 columns.",
        make_df(25000, 15)
      )
      metadata(card, "title") <- "Huge Listing"
      list(card)
    }
  )

  entries <- lapply(seq_along(cards), function(i) {
    fname <- sprintf("card_%03d.rds", i)
    saveRDS(cards[[i]], file.path(out_dir, fname))
    list(name = sprintf("card_%03d", i), path = fname)
  })
  names(entries) <- rep("teal_card", length(cards))

  rlist <- list(
    name = "teal Reporter",
    version = "1",
    id = "",
    cards = entries,
    metadata = list()
  )
  cat(jsonlite::toJSON(rlist, auto_unbox = TRUE, force = TRUE), file = file.path(out_dir, "Report.json"))
  out_dir
}

tm_report_loader <- function(label = "Report Loader Benchmark") {
  fixture_root <- tempfile("teal_reporter_app_fixtures_")
  dir.create(fixture_root, recursive = TRUE, showWarnings = FALSE)

  teal::module(
    label = label,
    datanames = NULL,
    ui = function(id) {
      ns <- shiny::NS(id)
      bslib::card(
        bslib::card_header("Load Large Saved Report into Teal Reporter"),
        shiny::p(
          "Simulates loading a persisted report into teal's shared Reporter.",
          "Compare timing and memory here, then inspect cards via Teal's Preview / Download / Reset buttons."
        ),
        shiny::selectInput(
          ns("preset"),
          "Report preset",
          choices = c(
            "50 moderate cards (plot + 30x8 table)" = "moderate_50",
            "10 large table cards (plot + 500x12 table)" = "large_tables_10",
            "1 huge card (25,000x15 table)" = "huge_1"
          )
        ),
        shiny::actionButton(
          ns("load_report"),
          "Load saved report (reporter$from_jsondir())",
          class = "btn-primary mb-3"
        ),
        shiny::verbatimTextOutput(ns("metrics"))
      )
    },
    server = function(id, reporter) {
      shiny::moduleServer(id, function(input, output, session) {
        last_metrics <- shiny::reactiveVal(
          "Click 'Load saved report' to measure reporter$from_jsondir()."
        )

        shiny::observeEvent(input$load_report, {
          report_dir <- build_report_dir(input$preset, fixture_root)

          gc_before <- gc(verbose = FALSE, reset = TRUE)
          t0 <- proc.time()[["elapsed"]]
          reporter$from_jsondir(report_dir)
          elapsed <- proc.time()[["elapsed"]] - t0
          gc_after <- gc(verbose = FALSE)

          ch <- reporter$.__enclos_env__$private$cached_html
          n_cached <- if (inherits(ch, "reactivevalues")) {
            length(shiny::isolate(names(ch)))
          } else {
            length(ch)
          }

          last_metrics(sprintf(
            paste(
              "Preset:                 %s",
              "Elapsed (from_jsondir): %.2f s",
              "Peak memory delta:      +%.1f MB",
              "Cards in reporter:      %d",
              "cached_html entries:    %d",
              sep = "\n"
            ),
            input$preset,
            elapsed,
            sum(gc_after[, 6]) - sum(gc_before[, 2]),
            length(shiny::isolate(reporter$get_cards())),
            n_cached
          ))
        })

        output$metrics <- shiny::renderText(last_metrics())

        session$onSessionEnded(function() unlink(fixture_root, recursive = TRUE))
      })
    }
  )
}

app <- teal::init(
  data = teal.data::teal_data(IRIS = iris, MTCARS = mtcars),
  modules = teal::modules(
    tm_report_loader(),
    teal::example_module()
  ),
  reporter = teal.reporter::Reporter$new()
)

shiny::shinyApp(app$ui, app$server)
