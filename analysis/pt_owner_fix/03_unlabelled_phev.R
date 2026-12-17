# Which plug-in hybrids do the 2014 and 2015 files label as ordinary hybrids? Compare plug-in counts by raw make x model x
# model year (consistent label) across the 2014-2017 cells.
suppressPackageStartupMessages(library(tidyverse)); options(width = 220)
W <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/pt_owner_fix/cells"
ev <- map(2014:2017, \(y) read_csv(file.path(W, sprintf("ev_%d.csv", y)), show_col_types = FALSE, col_types = cols(.default = "c", vehicles = "d")) |> mutate(year = y)) |>
  list_rbind() |> mutate(my = as.integer(model_year), mk = str_to_upper(make), md = str_to_upper(model))
cat("== plug-in hybrids (consistent label), model years to 2016, by raw make and model and file\n")
p <- ev |> filter(fuel_new == "PHEV", my <= 2016) |> summarise(n = sum(vehicles), .by = c(mk, md, year)) |>
  pivot_wider(names_from = year, values_from = n, values_fill = 0, names_sort = TRUE) |> arrange(desc(`2016`))
print(as.data.frame(p), row.names = FALSE)
cat("\n== by model year: cohorts with at least 300 plug-ins in the 2016 file and under half of that in the 2015 file\n")
q <- ev |> filter(fuel_new == "PHEV", my <= 2016) |> summarise(n = sum(vehicles), .by = c(mk, md, my, year)) |>
  pivot_wider(names_from = year, values_from = n, values_fill = 0, names_sort = TRUE) |> filter(`2015` < 0.5 * `2016`, `2016` >= 300) |> arrange(mk, md, my)
print(as.data.frame(q), row.names = FALSE)
