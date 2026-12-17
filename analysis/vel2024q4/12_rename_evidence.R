# Evidence for the renamed-model class repairs: vehicles by raw name, class and file year, all model years.
suppressPackageStartupMessages(library(tidyverse)); options(width = 250)
C <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/viod/class_fix"
P <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/viod/mm_panel/national_mm_panel.csv"
x <- readRDS(file.path(C, "reclass_all_names.rds")) |>
  mutate(final = coalesce(case_when(status %in% c("move", "no class -> target") ~ target, TRUE ~ cur), "(none)")) |>
  select(year, make, model, make_raw, model_raw, model_year, vehicles, final)
d26 <- read_csv("c:/users/ayip/documents/github/tempo-data/preprocessing/ldv-experian/segment_make_model_full_dictionary_2026.csv", show_col_types = FALSE) |>
  filter(!is.na(IHS2018MAKE), !is.na(IHS2018MODEL)) |> distinct(IHS2018MAKE, IHS2018MODEL, .keep_all = TRUE)
p <- read_csv(P, show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 4e5,
              col_select = c(snapshot, make, model, make_raw, model_raw, model_year, vehicles)) |>
  filter(snapshot %in% c("2023Q4", "2024Q4", "2025Q4")) |> mutate(year = as.integer(str_sub(snapshot, 1, 4)), IHS2018MAKE = str_to_upper(make_raw), IHS2018MODEL = str_to_upper(model_raw)) |>
  left_join(d26, by = join_by(IHS2018MAKE, IHS2018MODEL)) |> transmute(year, make, model, make_raw, model_raw, model_year, vehicles, final = coalesce(YipTEMPOClass, "(none)"))
all <- bind_rows(x, p)
saveRDS(all, "names_class_all_years.rds")
show <- function(flt, title, my = NULL) {
  cat("\n==", title, "(thousands)\n")
  d <- all |> filter({{ flt }})
  if (!is.null(my)) d <- d |> filter(model_year %in% my)
  d |> summarise(k = round(sum(vehicles) / 1e3, 1), mys = paste(range(model_year), collapse = "-"), .by = c(make, model, make_raw, model_raw, final, year)) |>
    summarise(mys = paste(range(as.integer(unlist(str_split(mys, "-")))), collapse = "-"), k = list(setNames(k, year)), .by = c(make, model, make_raw, model_raw, final)) |>
    unnest_wider(k) |> select(make, model, model_raw, final, mys, any_of(as.character(2014:2025))) |> arrange(make, model, model_raw) |> print(n = 60, width = 250)
}
show(make %in% c("CHEVROLET", "GMC") & (model %in% c("C/K 20", "C/K 30", "C/K 10") | str_detect(model_raw, "^(10|20|30)(/|$)|^C/K ?[123]0$|^[123]500$|^C/K ?[123]500$|^R/V")), "Chevrolet / GMC light trucks named by weight series")
show(str_detect(model, "BLAZER|TAHOE|JIMMY|YUKON") & model_year <= 1995, "Blazer / Tahoe / Jimmy / Yukon, model years to 1995")
show(make == "JEEP" & (str_detect(model, "CJ|SCRAMBLER|J-?10|J-?20|COMANCHE") | str_detect(model_raw, "CJ|SCRAMBLER")), "Jeep CJ, Scrambler, J-series")
