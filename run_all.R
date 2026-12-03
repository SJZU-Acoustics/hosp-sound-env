#!/usr/bin/env Rscript
# =============================================================================
# run_all.R -- reproduce the figures, tables and reported numbers of the article
# and its Supplementary Information.
#
#   Rscript run_all.R                (run from the repository root)
#
# Pipeline:  data/<workbook>.xlsx  ->  intermediate/  ->  output/
#   1. load_data.R writes the sheets of the workbook to intermediate/data/;
#   2. the analysis modules write their results to intermediate/;
#   3. the display scripts write the figures to output/figures/, the table
#      bodies to output/tables/ and the data behind each panel and table to
#      output/source-data/.
# Each script runs in its own R session. intermediate/ and output/ are created
# afresh on every run.
# =============================================================================
t0 <- Sys.time()
if (!dir.exists("code/analysis"))
  stop("Run from the repository root:  Rscript run_all.R")

unlink("output", recursive = TRUE)
unlink("intermediate", recursive = TRUE)
for (d in c("output/figures", "output/tables", "output/source-data", "intermediate/logs"))
  dir.create(d, recursive = TRUE, showWarnings = FALSE)

rscript <- file.path(R.home("bin"), "Rscript")
run <- function(script) {
  log <- file.path("intermediate/logs", sub("\\.R$", ".log", basename(script)))
  status <- system2(rscript, shQuote(script), stdout = log, stderr = log)
  message(sprintf("  %-4s %s", if (status == 0) "ok" else "FAIL", script))
  if (status != 0) stop("Script failed; see ", log, call. = FALSE)
}

message("== 1/3  Read the workbook ==")
run("load_data.R")

message("== 2/3  Analysis modules ==")
for (m in sort(list.files("code/analysis", pattern = "\\.R$", full.names = TRUE))) run(m)

message("== 3/3  Figures and tables ==")
for (f in c("fig1a_geography.R", "fig1_landscape.R", "fig2_state.R", "fig3_consequence.R",
            "fig4_response.R", "fig5_sources.R", "tab1_unit_league.R",
            "si_flow.R", "si_corpus_table.R", "si_tables.R"))
  run(file.path("code/figures", f))

message(sprintf("== Done in %.0f s. Results are in output/ ==",
                as.numeric(difftime(Sys.time(), t0, units = "secs"))))
