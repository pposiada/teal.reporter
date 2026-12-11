#!/usr/bin/env Rscript
# Creates a large test report in reports/stress_test_report/
# with many cards containing big rtables and ggplot2 plots.
# Run from the uteals package root: Rscript scripts/create_big_report.r

library(rtables)
library(ggplot2)
library(teal.reporter)
library(jsonlite)

report_dir <- file.path("reports", "stress_test_report")
if (dir.exists(report_dir)) unlink(report_dir, recursive = TRUE)
dir.create(report_dir, recursive = TRUE)

n_cards <- 30L # 30 cards — each ~1-5 MB serialized

cards_json <- list()

# Generate large fake data once
set.seed(42)
big_df <- data.frame(
  USUBJID = rep(paste0("SUBJ-", sprintf("%04d", seq_len(20000))), each = 5),
  AEDECOD = sample(paste0("AE_TERM_", seq_len(200)), 100000, replace = TRUE),
  AEBODSYS = sample(paste0("SOC_", seq_len(30)), 100000, replace = TRUE),
  AESEV = sample(c("MILD", "MODERATE", "SEVERE"), 100000, replace = TRUE),
  ARM = sample(c("Placebo", "Low Dose", "High Dose"), 100000, replace = TRUE),
  AGE = sample(18:85, 100000, replace = TRUE),
  SEX = sample(c("M", "F"), 100000, replace = TRUE),
  RACE = sample(c("WHITE", "BLACK", "ASIAN", "OTHER"), 100000, replace = TRUE),
  stringsAsFactors = FALSE
)

for (i in seq_len(n_cards)) {
  card_elements <- list()

  if (i %% 3 != 0) {
    # Table card — large rtables object
    lyt <- basic_table(title = sprintf("Adverse Events Summary - Card %d", i)) |>
      split_cols_by("ARM") |>
      split_rows_by("AEBODSYS", split_fun = drop_split_levels) |>
      split_rows_by("AEDECOD", split_fun = drop_split_levels) |>
      summarize_row_groups() |>
      analyze("AESEV", afun = function(x, ...) {
        in_rows(
          "N" = rcell(length(x), format = "xx"),
          "Mild" = rcell(sum(x == "MILD"), format = "xx"),
          "Moderate" = rcell(sum(x == "MODERATE"), format = "xx"),
          "Severe" = rcell(sum(x == "SEVERE"), format = "xx")
        )
      })
    tbl <- build_table(lyt, big_df)
    card_elements <- c(
      list(sprintf("## Table Card %d", i)),
      list(sprintf("Large AE table with %d rows", nrow(tbl))),
      list(tbl)
    )
  } else {
    # Plot card — heavy ggplot with many points
    p <- ggplot(big_df, aes(x = AGE, fill = ARM)) +
      geom_histogram(bins = 50, position = "dodge") +
      facet_wrap(~AEBODSYS, ncol = 5) +
      labs(title = sprintf("Age Distribution by SOC - Card %d", i)) +
      theme_minimal()
    # Record the plot so it serializes as a recordedplot
    tmp <- tempfile(fileext = ".png")
    png(tmp, width = 2400, height = 1800)
    print(p)
    rp <- recordPlot()
    dev.off()
    unlink(tmp)
    card_elements <- c(
      list(sprintf("## Plot Card %d", i)),
      list("Large faceted histogram"),
      list(rp)
    )
  }

  card <- do.call(teal_card, card_elements)
  metadata(card, "title") <- sprintf("Card %02d", i)

  # Save card as RDS
  rds_name <- sprintf("card_%02d.rds", i)
  saveRDS(card, file.path(report_dir, rds_name))

  card_id <- sprintf("card_%08x", as.integer(i * 12345 + 67890))
  card_entry <- list(name = card_id, path = rds_name)
  key <- if (i == 1L) "teal_card" else sprintf("teal_card.%d", i - 1L)
  cards_json[[key]] <- card_entry

  cat(sprintf("Card %d/%d created (%s)\n", i, n_cards, rds_name))
}

# Write Report.json
report_json <- list(
  name = "teal Reporter",
  version = "1",
  id = "stress_test_report",
  cards = cards_json,
  metadata = list()
)
cat(toJSON(report_json, auto_unbox = TRUE, force = TRUE),
  file = file.path(report_dir, "Report.json"))

# Write creator metadata
saveRDS(Sys.getenv("USER"), file.path(report_dir, ".creator.rds"))

total_size <- sum(file.size(list.files(report_dir, full.names = TRUE)))
cat(sprintf(
  "\nDone! Created %d cards in %s (total: %.1f MB)\n",
  n_cards, report_dir, total_size / 1024^2
))
