# Make/model lookup with the classes of data/raw/class_name_overrides.csv, for the 2024 cross-tabulation
# on Kestrel (kestrel/velocity_2024q4_1_crosstab.R reads it from ~/viod_reports/vel2024q4/).
# Names whose override covers only some model years are left as they are in the lookup: in the 2023+
# files those names hold only the model years that keep the lookup class (Audi ALLROAD, 2001-05).
# The lookup in the tempo-data repository is not changed. Run from the repo root.
suppressMessages(library(tidyverse))
src <- "c:/users/ayip/documents/github/tempo-data/preprocessing/ldv-experian/segment_make_model_full_dictionary_2026.csv"
d <- read_csv(src, show_col_types = FALSE, col_types = cols(.default = "c"))
ov <- read_csv("data/raw/class_name_overrides.csv", show_col_types = FALSE) |> filter(is.na(model_year_from), is.na(model_year_to)) |>
  transmute(IHS2018MAKE = make_raw, IHS2018MODEL = model_raw, new = class)
out <- d |> left_join(ov, by = join_by(IHS2018MAKE, IHS2018MODEL)) |> mutate(YipTEMPOClass = coalesce(new, YipTEMPOClass)) |> select(-new) |>
  bind_rows(ov |> anti_join(d, by = join_by(IHS2018MAKE, IHS2018MODEL)) |> rename(YipTEMPOClass = new))
chg <- out |> left_join(d |> distinct(IHS2018MAKE, IHS2018MODEL, .keep_all = TRUE) |> rename(old = YipTEMPOClass), by = join_by(IHS2018MAKE, IHS2018MODEL)) |>
  filter(is.na(old) | old != YipTEMPOClass) |> distinct()
print(as.data.frame(chg))
stopifnot(nrow(ov) == nrow(semi_join(ov, out |> rename(new = YipTEMPOClass), by = join_by(IHS2018MAKE, IHS2018MODEL, new)) |> distinct()))
write_csv(out, "analysis/rename_fix/segment_make_model_full_dictionary_2026.csv", na = "")
cat(nrow(d), "rows in the lookup,", nrow(out), "after the overrides;", nrow(chg), "changed or added\n")
