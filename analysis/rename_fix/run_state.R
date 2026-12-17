# Runs the data phases of survival.qmd (Phase 1 and 1b) outside the notebook for one data version.
# Usage (from the repo root): Rscript "analysis/rename_fix/run_state.R" <version> <out_dir>
#   original            interim files as first built (before the class, county and renamed-model repairs),
#                       no double-county filter, no coverage-break list (Tennessee 2014/15 only, in Phase 1b)
#   repaired_delivered  current interim files, delivered 2024 file
#   repaired_velocity   current interim files, Velocity-based 2024 file
#   repaired_alt_file   current interim files, 2024 file built from the alternative 2024 Q4 file (make and model)
# <out_dir> receives the CSVs the notebook writes to data/.
suppressPackageStartupMessages(library(tidyverse))
a <- commandArgs(trailingOnly = TRUE); version <- a[1]; OUT <- normalizePath(a[2], winslash = "/", mustWork = FALSE)
stopifnot(version %in% c("original", "repaired_delivered", "repaired_velocity", "repaired_alt_file"))
dir.create(OUT, showWarnings = FALSE, recursive = TRUE)
I <- "c:/users/ayip/OneDrive - NREL (1)/from eagle/experian/"
input_file <- function(year) {
  f <- paste0(I, "exp_", year, "_stock_interim.csv")
  if (version == "original") {
    for (s in c("_before_classfix", "_before_renamefix")) { g <- paste0(I, "exp_", year, "_stock_interim", s, ".csv"); if (file.exists(g)) return(g) }
  } else if (year == 2024 && version == "repaired_velocity") f <- paste0(I, "exp_2024_stock_interim_velocity.csv")
  else if (year == 2024 && version == "repaired_alt_file") f <- paste0(I, "exp_2024_stock_interim_alt_file.csv")
  f
}
qmd <- readLines("survival.qmd", encoding = "UTF-8")
starts <- which(str_detect(qmd, "^```[{]r"))
ends <- which(qmd == "```")
chunk <- function(label) {
  s <- starts[str_detect(qmd[starts], paste0("^```[{]r ", label, "[,}]"))]
  stopifnot(length(s) == 1)
  code <- qmd[(s + 1):(min(ends[ends > s]) - 1)]
  n1 <- sum(str_detect(code, fixed("file_path <- paste0(directory")))
  code <- str_replace(code, "^(\\s*)file_path <- paste0[(]directory.*$", "\\1file_path <- input_file(year); message(file_path)")
  code <- str_replace(code, fixed('surv_data_dir <- here::here("data")'), "surv_data_dir <- OUT")
  if (version == "original")
    code <- code |> str_replace(fixed("anti_join(doubled_county_rows, by = join_by(state_name, county_name, Region))"), "identity()") |>
      # the original national total included Tennessee 2014, so the age-mix counts do not balance without it
      str_replace(fixed("stopifnot(max(abs(agemix_net$net)) < 1e-3)"), "")
  code
}
run <- function(lab) {
  message("=== ", lab, " ==="); t0 <- Sys.time()
  eval(parse(text = chunk(lab), keep.source = FALSE), envir = globalenv())
  message("    ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min")
}
run("snapshot-2024")
snapshot_2024 <- c(repaired_velocity = "velocity", repaired_alt_file = "alt_file", repaired_delivered = "delivered", original = "delivered")[[version]]
breaks_all <- read_coverage_breaks
if (version == "original") read_coverage_breaks <- function() breaks_all() |> filter(FALSE)
for (lab in c("phase1-functions", "phase1-load-and-compute", "phase1-save-csvs")) run(lab)
if (version == "original") read_coverage_breaks <- function() breaks_all() |> filter(state_name == "Tennessee", year == 2014)
labs <- c("netimports-compute", "netimports-summaries", if (version != "original") c("netimports-greene-compat", "netimports-validate"))
for (lab in labs) run(lab)
message("version = ", version, "; snapshot_2024 = ", snapshot_2024, "; written to ", OUT, "; DONE")
