# Scan for vehicles that sit in one class in one year-end file and another class in the next:
# for every model family x model year, the class mix in consecutive files. A jump in the mix means
# Experian renamed part of the family and the old and new names carry different classes.
# Input: analysis/vel2024q4/names_class_all_years.rds (class of every raw name, model year and file year
# as the stock files stand). Run from the repo root.
suppressMessages(library(tidyverse)); options(width = 250)
n <- readRDS("analysis/vel2024q4/names_class_all_years.rds") |> filter(!is.na(model_year), model_year >= 1967)
mix <- n |> summarise(v = sum(vehicles), .by = c(make, model, model_year, year, final))
tot <- mix |> summarise(tot = sum(v), .by = c(make, model, model_year, year))
classes <- sort(unique(mix$final))
full <- tot |> cross_join(tibble(final = classes)) |> left_join(mix, by = join_by(make, model, model_year, year, final)) |> mutate(v = coalesce(v, 0), share = v / tot)
pair <- full |> inner_join(full |> transmute(make, model, model_year, final, year = year - 1, tot2 = tot, share2 = share), by = join_by(make, model, model_year, year, final)) |>
  filter(year + 1 - model_year >= 2) |>          # leave out model years still being sold
  mutate(d = share2 - share)
sw <- pair |> summarise(moved = sum(pmax(d, 0)) * first(pmin(tot, tot2)), share_moved = sum(pmax(d, 0)), tot = first(tot),
                        from = paste(final[d < -0.02], collapse = "+"), to = paste(final[d > 0.02], collapse = "+"), .by = c(make, model, model_year, year)) |>
  filter(share_moved >= 0.05, moved >= 200)
cat("== family x model-year x file-pair cases with a class-mix jump of 5+ points and 200+ vehicles:", nrow(sw), "\n")
cat("\n== by file-pair: vehicles implied to change class (thousands)\n")
sw |> summarise(cases = n(), k = round(sum(moved) / 1e3, 1), .by = year) |> arrange(year) |> mutate(pair = paste0(year, "/", year + 1)) |> print()
cat("\n== by family and direction (thousands of vehicles, summed over model years), all file-pairs\n")
fam <- sw |> summarise(k = round(sum(moved) / 1e3, 1), mys = paste(min(model_year), max(model_year), sep = "-"), pairs = paste(sort(unique(paste0(year, "/", (year + 1) %% 100))), collapse = " "),
                       .by = c(make, model, from, to)) |> arrange(desc(k))
print(fam, n = 80)
saveRDS(sw, "analysis/rename_fix/class_switch_scan.rds")
write_csv(fam, "analysis/rename_fix/class_switch_scan_by_family.csv")
