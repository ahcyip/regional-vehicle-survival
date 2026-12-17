# Would Experian's own segment have avoided the class switches? Uses the make/model cross-tabulations of the
# 2024Q2, 2024Q4 and 2025Q4 snapshots (the only delivered files with segment and body style, besides 2023Q4).
# Run from the repo root.
suppressMessages(library(tidyverse)); options(width = 250)
x <- map(c("2024Q2", "2024Q4", "2025Q4"), \(s) read_csv(sprintf("analysis/rename_fix/crosstab/crosstab_mm_%s.csv", s), show_col_types = FALSE)) |> list_rbind() |>
  mutate(mk = str_to_upper(make), md = str_to_upper(model), seg = coalesce(segmentation, "(blank)"),
         type = case_when(str_detect(seg, "^Pickup") ~ "Pickup", str_detect(seg, "^Car|Sport|Luxury Car|Exotic") ~ "Car", str_detect(seg, "SUV|CUV|Wagon") ~ "SUV/CUV",
                          str_detect(seg, "Van") ~ "Van", TRUE ~ seg))
cat("== segment values (million vehicles, 2024Q4)\n")
x |> filter(snapshot == "2024Q4") |> summarise(m = round(sum(vehicles) / 1e6, 2), .by = seg) |> arrange(desc(m)) |> as.data.frame() |> print()
ov <- read_csv("data/raw/class_name_overrides.csv", show_col_types = FALSE)
partners <- tribble(~mk, ~md, "GMC", "ENVOY~JIMMY", "CHEVROLET", "C/K 20", "CHEVROLET", "C/K 30", "CHEVROLET", "BLAZER", "JEEP", "SCRAMBLER", "HUMMER", "H2",
                    "AUDI", "A4 ALLROAD", "LAND ROVER", "DISCOVERY", "DODGE", "RAM VAN B250", "GMC", "VANDURA", "CHEVROLET", "EXPRESS 1500", "MINI", "COUNTRYMAN")
names_all <- bind_rows(ov |> transmute(mk = make_raw, md = model_raw), partners)
cat("\n== Experian segment and body style of the names on the override list and their partner names, 2024Q4 (thousands)\n")
x |> filter(snapshot == "2024Q4") |> semi_join(names_all, by = join_by(mk, md)) |>
  summarise(k = round(sum(vehicles) / 1e3, 1), mys = paste(min(model_year), max(model_year), sep = "-"), .by = c(mk, md, yip, seg)) |> filter(k >= 0.05) |>
  arrange(mk, md, desc(k)) |> as.data.frame() |> print()
cat("\n== share of vehicles with a blank segment, by model-year band and snapshot (%)\n")
x |> mutate(band = cut(model_year, c(0, 1980, 1990, 2000, 2010, 2030), labels = c("to 1980", "1981-90", "1991-2000", "2001-10", "2011+"))) |>
  summarise(blank = round(100 * sum(vehicles[seg %in% c("(blank)", "Other", "Unknown")]) / sum(vehicles), 2), .by = c(band, snapshot)) |>
  pivot_wider(names_from = snapshot, values_from = blank) |> arrange(band) |> as.data.frame() |> print()
cat("\n== stability of Experian's segment type between snapshots: vehicles whose make x model x model-year changes type mix (thousands)\n")
mix <- x |> summarise(v = sum(vehicles), .by = c(mk, md, model_year, snapshot, type))
tot <- mix |> summarise(tot = sum(v), .by = c(mk, md, model_year, snapshot))
cmp <- function(a, b) {
  A <- mix |> filter(snapshot == a) |> left_join(tot |> filter(snapshot == a), by = join_by(mk, md, model_year, snapshot)) |> transmute(mk, md, model_year, type, sa = v / tot, ta = tot)
  B <- mix |> filter(snapshot == b) |> left_join(tot |> filter(snapshot == b), by = join_by(mk, md, model_year, snapshot)) |> transmute(mk, md, model_year, type, sb = v / tot, tb = tot)
  full_join(A, B, by = join_by(mk, md, model_year, type)) |> mutate(across(c(sa, sb), \(v) coalesce(v, 0))) |>
    summarise(ta = max(ta, na.rm = TRUE), tb = max(tb, na.rm = TRUE), moved_share = sum(pmax(sb - sa, 0)), .by = c(mk, md, model_year)) |>
    filter(is.finite(ta), is.finite(tb), as.integer(str_sub(b, 1, 4)) - model_year >= 2) |> mutate(moved = moved_share * pmin(ta, tb))
}
for (p in list(c("2024Q2", "2024Q4"), c("2024Q4", "2025Q4"))) {
  r <- cmp(p[1], p[2])
  cat(p[1], "->", p[2], ": same name and model year in both:", round(sum(r$moved) / 1e3, 1), "thousand of", round(sum(pmin(r$ta, r$tb)) / 1e6, 1), "million\n")
  r |> filter(moved >= 200) |> summarise(k = round(sum(moved) / 1e3, 1), .by = c(mk, md)) |> slice_max(k, n = 8) |> as.data.frame() |> print()
}
