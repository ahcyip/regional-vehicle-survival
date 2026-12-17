# Runs locally. Order of the class repair of the 2014-2022 interim files:
#   1. interim_class_unmatched.R   (Kestrel)  vehicles with no class, from the raw files
#   2. interim_class_patch.R       (local)    first-pass name classes (class_assigned_to_names.csv)
#   3. interim_class_targets.R     (local)    this script: target class of every name on the 2023+ definitions
#   4. interim_class_named_cells.R (Kestrel)  raw vehicles of the names to re-class
#   5. interim_class_rebuild.R     (local)    rebuilds the files from the originals
# Target class of every raw make/model name in the 2014-2022 files, on the
# class definitions the 2023+ files use (segment_make_model_full_dictionary_2026).
suppressMessages(library(tidyverse))
options(width = 220)
C <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/viod/class_fix"
L <- "c:/users/ayip/documents/github/tempo-data/preprocessing/ldv-experian"
P <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/viod/mm_panel"
d23 <- read_csv(file.path(L, "segment_make_model_full_dictionary_2023.csv"), show_col_types = FALSE) |> filter(!is.na(IHS2018MODEL)) |>
  distinct(IHS2018MAKE, IHS2018MODEL, .keep_all = TRUE) |> rename(make_raw = IHS2018MAKE, model_raw = IHS2018MODEL, cur = YipTEMPOClass)
d26 <- read_csv(file.path(L, "segment_make_model_full_dictionary_2026.csv"), show_col_types = FALSE) |> filter(!is.na(IHS2018MODEL)) |>
  distinct(IHS2018MAKE, IHS2018MODEL, .keep_all = TRUE) |> rename(make_raw = IHS2018MAKE, model_raw = IHS2018MODEL, c26 = YipTEMPOClass)
panel <- read_csv(file.path(P, "national_mm_panel.csv"), show_col_types = FALSE,
                  col_select = c(snapshot, make, model, make_raw, model_raw, model_year, vehicles)) |>
  filter(str_ends(snapshot, "Q4")) |> mutate(year = as.integer(str_sub(snapshot, 1, 4))) |>
  summarise(vehicles = sum(vehicles), .by = c(year, make, model, make_raw, model_raw, model_year))
# classes the 2023 file gives each family, by model year and overall
new_era <- panel |> filter(year == 2023) |> left_join(d26, by = join_by(make_raw, model_raw)) |> filter(!is.na(c26))
dom <- function(d, by) d |> summarise(v = sum(vehicles), .by = all_of(c(by, "c26"))) |> mutate(share = v / sum(v), .by = all_of(by)) |>
  slice_max(v, n = 1, with_ties = FALSE, by = all_of(by))
fam_my <- dom(new_era, c("make", "model", "model_year")) |> select(make, model, model_year, t_my = c26, s_my = share)
fam    <- dom(new_era, c("make", "model")) |> select(make, model, t_fam = c26, s_fam = share)
names_new <- new_era |> distinct(make_raw, model_raw, t_name = c26)
old <- panel |> filter(year <= 2022) |>
  left_join(d23, by = join_by(make_raw, model_raw)) |> left_join(names_new, by = join_by(make_raw, model_raw)) |>
  left_join(fam_my, by = join_by(make, model, model_year)) |> left_join(fam, by = join_by(make, model)) |>
  mutate(target = case_when(!is.na(t_name) ~ t_name, !is.na(t_my) & s_my >= 0.9 ~ t_my, !is.na(t_fam) & s_fam >= 0.9 ~ t_fam, .default = NA_character_),
         basis = case_when(!is.na(t_name) ~ "same name in 2023 file", !is.na(t_my) & s_my >= 0.9 ~ "family, same model year", !is.na(t_fam) & s_fam >= 0.9 ~ "family, all model years",
                           !is.na(t_fam) ~ "family is mixed in 2023", .default = "family not in 2023 file"),
         status = case_when(is.na(cur) & !is.na(target) ~ "no class -> target", is.na(cur) ~ "no class, no target",
                            is.na(target) ~ "keep (no clear target)", cur == target ~ "same", .default = "move"))
cat("== vehicles by status and year (thousands)\n")
old |> summarise(k = round(sum(vehicles) / 1000), .by = c(year, status)) |> pivot_wider(names_from = year, values_from = k, values_fill = 0) |> print()
cat("== 'keep (no clear target)' by basis, 2020 (thousands)\n")
old |> filter(year == 2020, status == "keep (no clear target)") |> summarise(k = round(sum(vehicles) / 1000), .by = basis) |> print()
cat("== moves in 2020: largest names\n")
old |> filter(year == 2020, status == "move") |> summarise(k = round(sum(vehicles) / 1000), .by = c(make_raw, model_raw, cur, target, basis)) |> arrange(desc(k)) |> print(n = 45)
cat("== moves by class pair, 2016 / 2020 / 2022 (thousands)\n")
old |> filter(year %in% c(2016, 2020, 2022), status %in% c("move", "no class -> target")) |> mutate(cur = coalesce(cur, "(none)")) |>
  summarise(k = round(sum(vehicles) / 1000), .by = c(year, cur, target)) |> pivot_wider(names_from = year, values_from = k, values_fill = 0) |> arrange(desc(`2020`)) |> print(n = 40)
cat("== largest mixed families kept as they are, 2020\n")
old |> filter(year == 2020, basis == "family is mixed in 2023") |> summarise(k = round(sum(vehicles) / 1000), cur = paste(sort(unique(cur)), collapse = "/"), .by = c(make, model)) |>
  arrange(desc(k)) |> print(n = 15)
tg <- old |> filter(status %in% c("move", "no class -> target")) |> distinct(year, make_raw, model_raw, model_year, cur, target, basis)
saveRDS(old, file.path(C, "reclass_all_names.rds"))
write_csv(tg, file.path(C, "reclass_targets.csv"))
write_csv(tg |> distinct(year, make_raw, model_raw), file.path(C, "reclass_names_by_year.csv"))
cat("names x years to extract:", nrow(distinct(tg, year, make_raw, model_raw)), "\n")
