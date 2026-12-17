# What fuel codes do the interim stock files hold, and which files still hold the doubled county copies?
suppressPackageStartupMessages({library(tidyverse); library(data.table)}); options(width = 220)
I <- "C:/Users/ayip/OneDrive - NREL (1)/from eagle/experian/"
wrong <- tribble(~state_name, ~county_name, ~code,
  "Maryland","Baltimore","24510","Maryland","Baltimore City","24005","Missouri","Saint Louis","29510","Missouri","Saint Louis City","29189",
  "Virginia","Bedford","51515","Virginia","Fairfax","51600","Virginia","Fairfax City","51059","Virginia","Franklin","51620","Virginia","Franklin City","51067",
  "Virginia","Richmond","51760","Virginia","Richmond City","51159","Virginia","Roanoke","51770","Virginia","Roanoke City","51161")
files <- c(setNames(paste0(I, "exp_", 2014:2025, "_stock_interim.csv"), 2014:2025), `2024alt` = paste0(I, "exp_2024_stock_interim_alt_file.csv"))
res <- imap(files, \(f, y) {
  d <- fread(f, colClasses = list(character = intersect(c("Region", "FIPS_5"), names(fread(f, nrows = 1))))) |> as_tibble()
  code <- intersect(c("Region", "FIPS_5"), names(d)); d$code <- str_pad(d[[code]], 5, pad = "0")
  w <- d |> semi_join(wrong, by = join_by(state_name, county_name, code))
  city <- d |> filter(str_detect(county_name, regex("city$", ignore_case = TRUE)), state_name %in% c("Maryland", "Missouri", "Virginia")) |>
    summarise(stock = sum(stock), .by = c(state_name, county_name, code)) |> filter(county_name %in% wrong$county_name)
  list(tot = tibble(file = y, total = sum(d$stock), wrong_pair_rows = nrow(w), wrong_pair_stock = sum(w$stock), codecol = code),
       fuel = d |> summarise(stock = sum(stock), .by = c(tempo_fuel_type_with_range, Tech, Tech2, Tech3)) |> mutate(file = y),
       city = city |> mutate(file = y))
})
print(map(res, "tot") |> list_rbind() |> as.data.frame())
fu <- map(res, "fuel") |> list_rbind()
print(fu |> mutate(k = round(stock / 1e3)) |> select(-stock) |> pivot_wider(names_from = file, values_from = k) |> arrange(Tech, tempo_fuel_type_with_range) |> as.data.frame())
print(map(res, "city") |> list_rbind() |> filter(file %in% c("2014", "2022", "2023", "2024alt", "2025")) |> arrange(file, state_name, county_name) |> as.data.frame())
