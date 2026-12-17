suppressPackageStartupMessages(library(tidyverse)); options(width = 200)
I <- "c:/users/ayip/OneDrive - NREL (1)/from eagle/experian/"
rd <- \(f, y) read_csv(paste0(I, f), col_select = c(yip_tempo_class, vehicle_model_year, stock), show_col_types = FALSE, guess_max = 1e5) |>
  summarise(stock = sum(stock, na.rm = TRUE), .by = c(yip_tempo_class, vehicle_model_year)) |> mutate(file = y)
x <- bind_rows(rd("exp_2022_stock_interim.csv", "2022"), rd("exp_2023_stock_interim.csv", "2023"), rd("exp_2024_stock_interim.csv", "2024 delivered"),
               rd("exp_2024_stock_interim_alt_file.csv", "2024 alt"), rd("exp_2025_stock_interim.csv", "2025"))
ent <- function(f1, f2, y1) {
  a <- x |> filter(file == f1, vehicle_model_year >= y1); b <- x |> filter(file == f2, vehicle_model_year >= y1)
  tibble(pair = paste(f1, "->", f2), all_vehicles = round((sum(b$stock) - sum(a$stock)) / 1e6, 2),
         ldv = round((sum(b$stock[b$yip_tempo_class %in% c("Compact", "Midsize", "SUV", "Pickup")]) - sum(a$stock[a$yip_tempo_class %in% c("Compact", "Midsize", "SUV", "Pickup")])) / 1e6, 2))
}
print(bind_rows(ent("2022", "2023", 2022), ent("2023", "2024 delivered", 2023), ent("2023", "2024 alt", 2023), ent("2024 delivered", "2025", 2024), ent("2024 alt", "2025", 2024)))
print(x |> summarise(total_m = round(sum(stock) / 1e6, 2), .by = file))
