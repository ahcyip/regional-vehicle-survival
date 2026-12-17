# Is the 2016 -> 2017 fall in young organization vehicles a re-coding between owner types? Compare organization and individual counts of
# vehicles aged <=1 (and all ages) in the 2016 and 2017 files, by state.
suppressPackageStartupMessages(library(tidyverse)); options(width = 220, pillar.sigfig = 4)
x <- readRDS("cache_county.rds") |> filter(year %in% 2014:2019)
y <- x |> mutate(young = year - vehicle_model_year <= 1) |> summarise(k = sum(stock) / 1e3, .by = c(state_name, regtype, young, year))
w <- y |> filter(young) |> select(-young) |> pivot_wider(names_from = c(regtype, year), values_from = k)
d <- w |> transmute(state_name, org16 = orgorflt_2016, org17 = orgorflt_2017, org_chg = org17 - org16, org_pct = 100 * (org17 / org16 - 1),
                    ind16 = indivnonflt_2016, ind17 = indivnonflt_2017, ind_chg = ind17 - ind16, ind_pct = 100 * (ind17 / ind16 - 1),
                    prior_org_pct = 100 * (orgorflt_2016 / orgorflt_2015 - 1), prior_ind_pct = 100 * (indivnonflt_2016 / indivnonflt_2015 - 1), next_org_pct = 100 * (orgorflt_2018 / orgorflt_2017 - 1))
cat("== vehicles aged <=1, thousands: states with the largest fall in organization count, 2016 file to 2017 file\n")
d |> arrange(org_chg) |> head(14) |> mutate(across(where(is.numeric), \(v) round(v, 1))) |> print(n = 14)
cat("\n== national, aged <=1, thousands by owner type and file\n")
y |> filter(young) |> summarise(k = round(sum(k)), .by = c(regtype, year)) |> pivot_wider(names_from = year, values_from = k) |> print()
cat("\n== states where org fell by more than 30% (aged <=1): count and share of the national fall\n")
big <- d |> filter(org_pct < -30); cat(nrow(big), "states:", paste(big$state_name, collapse = ", "), "\n")
cat("their org change:", round(sum(big$org_chg)), "k; their individual change:", round(sum(big$ind_chg)), "k; national org change:", round(sum(d$org_chg)), "k; national individual change:", round(sum(d$ind_chg)), "k\n")
cat("\n== effect on rates: New Jersey and Indiana, Age1 1-3, 2015/16, 2016/17, 2017/18, by owner type and all owners\n")
cnt <- x |> filter(state_name %in% c("New Jersey", "Indiana")) |> summarise(n = sum(stock), .by = c(state_name, regtype, year, vehicle_model_year))
al <- cnt |> summarise(n = sum(n), .by = c(state_name, year, vehicle_model_year)) |> mutate(regtype = "ALL")
bind_rows(cnt, al) |> (\(z) inner_join(z, z |> mutate(year = year - 1) |> rename(n2 = n), join_by(state_name, regtype, year, vehicle_model_year)))() |>
  mutate(Age1 = year - vehicle_model_year) |> filter(between(Age1, 1, 3), year %in% 2015:2017) |>
  summarise(rate = round(100 * sum(n2) / sum(n), 1), .by = c(state_name, regtype, year)) |> pivot_wider(names_from = year, values_from = rate) |> arrange(state_name, regtype) |> print()
