suppressPackageStartupMessages(library(tidyverse)); options(width = 230)
old <- "vel2024q4/reports_with_delivered_2024"
rd2 <- \(d, f) bind_rows(delivered = read_csv(file.path(old, d, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE),
                         velocity = read_csv(file.path(d, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE), .id = "src")
w <- rd2("ev", "state_net_flows_by_powertrain_window.csv")
cat("== EV report: columns", paste(names(w), collapse = ", "), "\n")
print(head(w, 3))
a <- rd2("population", "A_estimates.csv"); cat("\n== population: A estimates\n"); print(a, n = 40)
e <- rd2("population", "explained_share.csv"); cat("\n== population: explained share\n"); print(e, n = 60)
