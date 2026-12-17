# Runs the data phases of survival.qmd (Phase 1 and Phase 1b) outside the notebook.
# Usage (from the repo root): Rscript "analysis/vel2024q4/04_run_pipeline.R"
suppressPackageStartupMessages(library(tidyverse))
qmd <- readLines("survival.qmd", encoding = "UTF-8")
starts <- which(str_detect(qmd, "^```[{]r"))
ends <- which(qmd == "```")
chunk <- function(label) {
  s <- starts[str_detect(qmd[starts], paste0("^```[{]r ", label, "[,}]"))]
  stopifnot(length(s) == 1)
  qmd[(s + 1):(min(ends[ends > s]) - 1)]
}
for (lab in c("snapshot-2024", "phase1-functions", "phase1-load-and-compute", "phase1-save-csvs",
              "netimports-compute", "netimports-summaries", "netimports-greene-compat", "netimports-validate")) {
  message("=== ", lab, " ===")
  t0 <- Sys.time()
  eval(parse(text = chunk(lab), keep.source = FALSE), envir = globalenv())
  message("    ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
}
message("snapshot_2024 = ", snapshot_2024, "; DONE")
