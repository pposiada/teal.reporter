# Creates a large stress-test report in reports/stress_test_report/
# with many cards containing big rtables and ggplot2 plots.
# Source from the teal.reporter repo root: source("scripts/create_big_report.r")

library(rtables)
library(ggplot2)
library(teal.reporter)

report_dir <- file.path("reports", "stress_test_report")
n_cards <- 30L # 30 cards — each ~1-5 MB serialized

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
message("[create_big_report] Data generated (100,000 rows x 8 cols)")

cards <- vector("list", n_cards)
t_total <- proc.time()[["elapsed"]]

message(sprintf("[create_big_report] Building %d cards...", n_cards))

for (i in seq_len(n_cards)) {
  t_card <- proc.time()[["elapsed"]]

  if (i %% 3 != 0) {
    message(sprintf("  [%d/%d] Building table card...", i, n_cards))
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
    card <- teal_card(
      sprintf("## Table Card %d", i),
      sprintf("Large AE table with %d rows", nrow(tbl)),
      tbl
    )
  } else {
    message(sprintf("  [%d/%d] Building plot card...", i, n_cards))
    # Plot card — heavy ggplot with many points
    p <- ggplot(big_df, aes(x = AGE, fill = ARM)) +
      geom_histogram(bins = 50, position = "dodge") +
      facet_wrap(~AEBODSYS, ncol = 5) +
      labs(title = sprintf("Age Distribution by SOC - Card %d", i)) +
      theme_minimal()
    tmp <- tempfile(fileext = ".png")
    png(tmp, width = 2400, height = 1800)
    print(p)
    rp <- recordPlot()
    dev.off()
    unlink(tmp)
    card <- teal_card(
      sprintf("## Plot Card %d", i),
      "Large faceted histogram",
      rp
    )
  }

  metadata(card, "title") <- sprintf("Card %02d", i)
  cards[[i]] <- card
  message(sprintf("  [%d/%d] Done (%.2fs)", i, n_cards, proc.time()[["elapsed"]] - t_card))
}

message(sprintf("[create_big_report] Appending cards to Reporter..."))
reporter <- Reporter$new()
reporter$append_cards(cards)

message(sprintf("[create_big_report] Saving to %s ...", report_dir))
reporter$to_jsondir(report_dir)

total_size <- sum(file.size(list.files(report_dir, full.names = TRUE)))
message(sprintf(
  "[create_big_report] Done! %d cards saved to %s (%.1f MB, %.1fs total)",
  n_cards, report_dir, total_size / 1024^2, proc.time()[["elapsed"]] - t_total
))
