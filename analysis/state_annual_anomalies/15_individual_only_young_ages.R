# Does the individual-only rate look more normal than the all-owner rate in the states with young-age outflows?
# Pairs starting 2017-2024 only (consistent owner-type coding, see 13/14). Rates pooled over those 8 pairs, CY2/CY1 by Age1.
# "Normal" is judged against the national rate of the same owner group, because individual-only is not a closed
# population (vehicles pass from organisations to individuals), so its national rate is itself above the all-owner rate.
suppressPackageStartupMessages(library(tidyverse)); options(width = 220, pillar.sigfig = 4)
x <- readRDS("cache_county.rds") |> filter(year != 2024.1)
cnt <- x |> summarise(n = sum(stock), .by = c(state_name, regtype, year, vehicle_model_year))
pr <- cnt |> inner_join(cnt |> mutate(year = year - 1) |> rename(n2 = n), join_by(state_name, regtype, year, vehicle_model_year)) |>
  mutate(Age1 = year - vehicle_model_year) |> filter(year >= 2017, between(Age1, 0, 20))

rates <- function(d, by = character()) d |> summarise(CY1 = sum(n), CY2 = sum(n2), .by = all_of(c(by, "Age1"))) |> mutate(rate = 100 * CY2 / CY1)
st <- bind_rows(rates(pr, "state_name") |> mutate(owner = "All owners"),
                rates(pr |> filter(regtype == "indivnonflt"), "state_name") |> mutate(owner = "Individual only"))
nat <- bind_rows(rates(pr) |> mutate(owner = "All owners"),
                 rates(pr |> filter(regtype == "indivnonflt")) |> mutate(owner = "Individual only")) |> select(owner, Age1, nat_rate = rate)
d <- st |> left_join(nat, join_by(owner, Age1)) |> mutate(dev = rate - nat_rate, veh_k = CY1 * dev / 100 / 8 / 1e3)

focus <- c("New York", "New Jersey", "Michigan", "Oklahoma", "Missouri", "Maryland", "Florida", "California")
focus <- focus[focus %in% unique(d$state_name)]
if (length(focus) < 8) { cat("state names in cache:\n"); print(sort(unique(d$state_name))[1:12]) }

cat("\n== National rates by owner group (pairs 2017/18-2024/25 pooled)\n")
nat |> filter(Age1 <= 8) |> arrange(Age1) |> pivot_wider(names_from = owner, values_from = nat_rate) |> mutate(across(-Age1, \(v) round(v, 1))) |> print()

cat("\n== State rate (and deviation from national of the same owner group), Age1 1-6\n")
d |> filter(state_name %in% focus, between(Age1, 1, 6)) |> mutate(cell = sprintf("%.1f (%+.1f)", rate, dev)) |>
  select(state_name, owner, Age1, cell) |> pivot_wider(names_from = Age1, values_from = cell, names_prefix = "age") |>
  arrange(match(state_name, focus), owner) |> print(n = 20)

cat("\n== Summary at Age1 1-4: mean deviation from national (points) and vehicles per pair (thousand), by owner group; and ages 5-15\n")
summ <- d |> filter(state_name %in% focus) |> mutate(band = case_when(between(Age1, 1, 4) ~ "ages1to4", between(Age1, 5, 15) ~ "ages5to15")) |> filter(!is.na(band)) |>
  summarise(dev = sum(CY1 * dev) / sum(CY1), veh_k = sum(veh_k), .by = c(state_name, owner, band)) |>
  pivot_wider(names_from = c(band, owner), values_from = c(dev, veh_k), names_glue = "{.value}_{band}_{owner}") |> arrange(match(state_name, focus))
summ |> mutate(across(where(is.numeric), \(v) round(v, 1))) |> print(width = 220)
write_csv(d |> filter(state_name %in% focus), "individual_only_young_ages.csv")

cat("\n== Chained survival from Age1 1 through 10 (product of the ten pooled rates), percent\n")
d |> filter(state_name %in% focus, between(Age1, 1, 10)) |> summarise(state = 100 * prod(rate / 100), national = 100 * prod(nat_rate / 100), .by = c(state_name, owner)) |>
  mutate(ratio = state / national) |> arrange(match(state_name, focus), owner) |> mutate(across(where(is.numeric), \(v) round(v, 2))) |> print(n = 20)

# figure
pd <- bind_rows(d |> filter(state_name %in% focus) |> transmute(state_name, owner, Age1, rate, series = "State"),
                expand_grid(state_name = focus, nat) |> transmute(state_name, owner, Age1, rate = nat_rate, series = "National")) |>
  mutate(state_name = factor(state_name, levels = focus), series = factor(series, levels = c("State", "National")))
p <- ggplot(pd |> filter(Age1 <= 15), aes(Age1, rate, colour = owner, linetype = series, linewidth = series)) +
  geom_hline(yintercept = 100, colour = "grey70", linewidth = 0.3) + geom_line() + facet_wrap(vars(state_name), nrow = 2) +
  scale_colour_manual(values = c("All owners" = "#1f4e79", "Individual only" = "#c8501e"), name = NULL) +
  scale_linetype_manual(values = c(State = "solid", National = "22"), name = NULL) + scale_linewidth_manual(values = c(State = 0.9, National = 0.5), guide = "none") +
  scale_x_continuous(breaks = seq(0, 15, 3)) + scale_y_continuous(labels = \(v) paste0(v, "%")) + coord_cartesian(ylim = c(40, 125)) +
  labs(x = "Vehicle age at the first year-end (years)", y = "Annual net survival rate",
       title = "Annual net survival at young ages: all owners and individually registered vehicles only",
       subtitle = "Year-pairs 2017/18 to 2024/25 pooled. Dashed lines are the national rate for the same owner group.") +
  theme_minimal(base_size = 11) + theme(legend.position = "top", panel.grid.minor = element_blank(), plot.title = element_text(face = "bold"))
ggsave("fig6_individual_only_young_ages.png", p, width = 12, height = 6.2, dpi = 200, bg = "white")
