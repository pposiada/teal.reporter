# Standalone benchmark for PR #473 (can be run from any working directory)
# Requires: git on PATH, pkgload, processx, ggplot2 (plus teal.reporter Imports)

work_dir <- tempfile("teal_reporter_pr473_bench_")
dir.create(work_dir, recursive = TRUE)
on.exit(unlink(work_dir, recursive = TRUE), add = TRUE)

clone_repo <- function(url, branch, dest) {
  status <- system2(
    "git",
    c("clone", "--depth", "1", "--quiet", "--branch", branch, url, dest)
  )
  stopifnot(status == 0L)
  dest
}

variants <- list(
  base = clone_repo(
    "https://github.com/pharmaverse/teal.reporter.git",
    "main",
    file.path(work_dir, "base")
  ),
  pr = clone_repo(
    "https://github.com/pposiada/teal.reporter.git",
    "perf/optimize-reporter-loading",
    file.path(work_dir, "pr")
  )
)

rscript_exe <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
fixtures_dir <- file.path(work_dir, "fixtures")
dir.create(fixtures_dir, recursive = TRUE)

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

# 1. Build the 4 fixtures used in the PR table
build_fixtures <- function() {
  suppressPackageStartupMessages(pkgload::load_all(variants$pr, quiet = TRUE))
  base_plot <- ggplot2::ggplot(mtcars, ggplot2::aes(x = wt, y = mpg)) +
    ggplot2::geom_point()

  # 50 moderate cards (markdown + code + ggplot + 30x8 df)
  dir_a <- file.path(fixtures_dir, "scenario_a")
  dir.create(dir_a, recursive = TRUE)
  df_a <- make_df(30, 8)
  cards_a <- lapply(seq_len(50), function(i) {
    card <- teal_card(
      sprintf("## Analysis Card %d", i),
      sprintf("Summary paragraph for card %d with diagnostic details.", i),
      code_chunk(sprintf("head(df_%d)", i), lang = "R"),
      base_plot,
      df_a
    )
    metadata(card, "title") <- sprintf("Card %02d", i)
    card
  })
  Reporter$new()$append_cards(cards_a)$to_jsondir(dir_a)

  # 10 large table cards (500x12 df + ggplot)
  dir_b <- file.path(fixtures_dir, "scenario_b")
  dir.create(dir_b, recursive = TRUE)
  df_b <- make_df(500, 12)
  cards_b <- lapply(seq_len(10), function(i) {
    card <- teal_card(
      sprintf("## Large Table Card %d", i),
      "Clinical listing summary.",
      base_plot,
      df_b
    )
    metadata(card, "title") <- sprintf("Large Table %02d", i)
    card
  })
  Reporter$new()$append_cards(cards_b)$to_jsondir(dir_b)

  # 1 huge card (25,000x15 df)
  dir_c <- file.path(fixtures_dir, "scenario_c")
  dir.create(dir_c, recursive = TRUE)
  card_c <- teal_card(
    "## Huge Listing Card",
    "Contains 25,000 rows x 15 columns.",
    make_df(25000, 15)
  )
  metadata(card_c, "title") <- "Huge Listing"
  Reporter$new()$append_cards(card_c)$to_jsondir(dir_c)

  # 5-card subset for 5x reload/reset cycle
  dir_d <- file.path(fixtures_dir, "scenario_d")
  dir.create(dir_d, recursive = TRUE)
  Reporter$new()$append_cards(cards_a[1:5])$to_jsondir(dir_d)
}

build_fixtures()

# 2. Isolated subprocess worker for clean elapsed time and gc() peak memory
worker_script <- file.path(work_dir, "worker.R")
writeLines('
args <- commandArgs(trailingOnly = TRUE)
variant_path <- args[1]
scenario     <- args[2]
fixture_dir  <- args[3]

suppressPackageStartupMessages(pkgload::load_all(variant_path, quiet = TRUE))
mem_snap <- function(m) list(used_mb = sum(m[, 2]), max_mb = sum(m[, 6]))

if (scenario %in% c("A_load", "B_load", "C_load")) {
  r <- Reporter$new()
  b0 <- mem_snap(gc(verbose = FALSE, reset = TRUE))
  t0 <- proc.time()[["elapsed"]]
  r$from_jsondir(fixture_dir)
  elapsed <- proc.time()[["elapsed"]] - t0
  g1 <- mem_snap(gc(verbose = FALSE))
  cat(sprintf("RESULT|%.2fs (+%.1f MB peak)\n", elapsed, g1$max_mb - b0$used_mb))

} else if (scenario == "A_save") {
  r <- Reporter$new()
  r$from_jsondir(fixture_dir)
  out_dir <- tempfile("save_bench_")
  dir.create(out_dir)
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)

  before_rds <- list.files(tempdir(), pattern = "\\\\.rds$", full.names = TRUE)
  t0 <- proc.time()[["elapsed"]]
  r$to_jsondir(out_dir)
  elapsed <- proc.time()[["elapsed"]] - t0
  after_rds <- list.files(tempdir(), pattern = "\\\\.rds$", full.names = TRUE)
  leaked <- setdiff(after_rds, before_rds)
  leaked_mb <- if (length(leaked)) sum(file.info(leaked)$size, na.rm = TRUE) / 1024^2 else 0
  if (length(leaked)) unlink(leaked)
  cat(sprintf("RESULT|%.2fs (%d leaked .rds / %.2f MB)\n", elapsed, length(leaked), leaked_mb))

} else if (scenario == "D_leak") {
  r <- Reporter$new()
  cache_len <- integer(5)
  elapsed_vec <- numeric(5)
  for (i in seq_len(5)) {
    t0 <- proc.time()[["elapsed"]]
    r$from_jsondir(fixture_dir)
    elapsed_vec[i] <- proc.time()[["elapsed"]] - t0
    ch <- r$.__enclos_env__$private$cached_html
    cache_len[i] <- if (inherits(ch, "reactivevalues")) length(shiny::isolate(names(ch))) else length(ch)
  }
  cat(sprintf("RESULT|%.2fs (%d -> %d cached entries)\n", sum(elapsed_vec), cache_len[1], cache_len[5]))
}
', worker_script)

run_case <- function(variant_path, scenario, fixture_subdir, timeout_sec = 120) {
  res <- tryCatch(
    processx::run(
      command = rscript_exe,
      args = c(worker_script, variant_path, scenario, file.path(fixtures_dir, fixture_subdir)),
      timeout = timeout_sec,
      error_on_status = FALSE
    ),
    error = function(e) list(timeout = TRUE)
  )
  if (isTRUE(res$timeout)) return(sprintf(">%ds (timeout)", timeout_sec))
  rline <- grep("^RESULT\\|", strsplit(res$stdout, "\r?\n")[[1]], value = TRUE)
  sub("^RESULT\\|", "", rline[1])
}

# 3. Run the exact 5 PR scenarios and print comparison table
scenarios <- list(
  list(label = "from_jsondir() — 50 moderate cards",    id = "A_load", dir = "scenario_a"),
  list(label = "from_jsondir() — 10 large table cards",  id = "B_load", dir = "scenario_b"),
  list(label = "from_jsondir() — 1 huge card (25k×15)",  id = "C_load", dir = "scenario_c"),
  list(label = "to_jsondir()   — 50 moderate cards",     id = "A_save", dir = "scenario_a"),
  list(label = "5× reload/reset cycle (5 cards)",        id = "D_leak", dir = "scenario_d")
)

for (s in scenarios) {
  base_res <- run_case(variants$base, s$id, s$dir)
  pr_res   <- run_case(variants$pr,   s$id, s$dir)
  cat(sprintf("%-40s | base: %-30s | PR: %s\n", s$label, base_res, pr_res))
}
