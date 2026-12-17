suppressPackageStartupMessages(library(tidyverse)); options(width = 220)
NEW <- "est net flows"; OLD <- "analysis/vel2024q4/reports_with_velocity_2024"
# Since 2026-12-09 the current report outputs are split: net-flow outputs in est net flows/, the others
# (makemodel/, cohort/, survival by powertrain in ev/) in docs/figures/. cur() finds a file in either place.
FIG <- "docs/figures"
cur <- function(...) { a <- file.path(NEW, ...); b <- file.path(FIG, ...); if (!file.exists(a) && file.exists(b)) b else a }
ls_cur <- function(d, ...) union(list.files(file.path(NEW, d), ...), list.files(file.path(FIG, d), ...))
rd <- \(p) read_csv(p, show_col_types = FALSE)
o <- rd(file.path(OLD, "ev/national_survival_by_powertrain.csv")); n <- rd(cur("ev/national_survival_by_powertrain.csv"))
cat("== ev national_survival_by_powertrain: columns", names(o), "\n")
key <- intersect(names(o), c("Tech", "Age1", "year_pair", "yearpair", "window", "VehicleClass", "age"))
print(key)
cat("rows only in old:\n"); print(anti_join(o, n, by = key) |> summarise(n = n(), across(any_of(c("Age1", "age")), list(min = min, max = max)), .by = any_of(c("Tech"))))
cat("rows only in new:", nrow(anti_join(n, o, by = key)), "\n")
j <- inner_join(o, n, by = key, suffix = c("_o", "_n"))
num <- names(o)[map_lgl(o, is.numeric)] |> setdiff(key)
for (v in num) cat(v, ": max abs change", signif(max(abs(j[[paste0(v, "_n")]] - j[[paste0(v, "_o")]]), na.rm = TRUE), 3), "\n")
o <- rd(file.path(OLD, "individual_only/check_individual_share_by_file.csv")); n <- rd(cur("individual_only/check_individual_share_by_file.csv"))
cat("\n== individual_only check_individual_share_by_file: columns", names(o), "\n")
k2 <- names(o)[1:2]; print(anti_join(o, n, by = k2)); print(anti_join(n, o, by = k2))
r <- full_join(rd(file.path(OLD, "by_year/netimports_rates_by_year_old.csv")), rd(cur("by_year/netimports_rates_by_year_old.csv")),
               by = c("VehicleClass", "statename", "year", "yearpair"), suffix = c("_velocity", "_alt"))
cat("\n== net imports by year: sign changes\n")
print(r |> filter(sign(rate_alt) != sign(rate_velocity)) |> transmute(VehicleClass, statename, yearpair, rate_velocity_pct = 100 * rate_velocity, rate_alt_pct = 100 * rate_alt, count_velocity = round(count_velocity), count_alt = round(count_alt)))
