# Reproduce Gohlke (FY2020 VTO Analysis Annual Progress Report, DOE/EE-2331, section I.12, Figure I.12.5):
#   implicit survivability(model year x) = registrations of model year x in a snapshot / sales in calendar year x
#   logistic fit: S = 1 - (1 + exp(-beta * ((T - x) - t0)))^-1, least squares for t0 (median life) and beta (rate)
# with the Honda Civic from the national make/model panel, then the model year x snapshot year matrix.
# Sales: U.S. calendar-year Honda Civic sales, Wikipedia "Honda Civic" (source given there: Honda Digital Factbook), fetched 2026-12-10.
# Run from the repo root: Rscript analysis/implicit_survivability/01_civic_implicit_survivability.R
suppressPackageStartupMessages(library(tidyverse)); options(width = 200, pillar.sigfig = 4)
out <- "analysis/implicit_survivability"; fig <- "docs/figures/makemodel"
pd <- "analysis/viod/mm_panel"
panel <- read_csv(file.path(pd, "national_mm_panel.csv"), show_col_types = FALSE)
alt <- read_csv(file.path(pd, "national_mm_panel_2024Q4_alt_file.csv"), show_col_types = FALSE) |> mutate(snapshot = "2024Q4")
panel <- bind_rows(filter(panel, snapshot != "2024Q4"), alt) |> filter(str_ends(snapshot, "Q4")) |> mutate(T = as.integer(str_sub(snapshot, 1, 4)))   # year-end snapshots
groups <- list(`Honda Civic` = \(d) d$make == "HONDA" & str_detect(d$model, "^CIVIC"), `Toyota Corolla` = \(d) d$make == "TOYOTA" & d$model == "COROLLA",
               `Toyota Camry` = \(d) d$make == "TOYOTA" & d$model == "CAMRY", `Honda Accord` = \(d) d$make == "HONDA" & d$model == "ACCORD",
               `Ford F-150` = \(d) d$make == "FORD" & d$model == "F-150", `Chevrolet Silverado 1500` = \(d) d$make == "CHEVROLET" & d$model == "SILVERADO 1500",
               `All vehicles` = \(d) rep(TRUE, nrow(d)))
cnt <- imap(groups, \(f, nm) panel[f(panel), ] |> summarise(n = sum(vehicles), .by = c(T, model_year)) |> mutate(vehicle = nm)) |> list_rbind() |> filter(!is.na(model_year))
sales <- read_csv(file.path(out, "honda_civic_us_sales_by_year.csv"), show_col_types = FALSE)
civic <- cnt |> filter(vehicle == "Honda Civic") |> inner_join(sales, join_by(model_year == year)) |> mutate(implicit = n / us_sales, age = T - model_year)

logi <- \(age, t0, b) 1 - 1 / (1 + exp(-b * (age - t0)))
fit1 <- \(d) { o <- optim(c(17, 0.3), \(p) sum((d$implicit - logi(d$age, p[1], p[2]))^2)); tibble(t0 = o$par[1], beta = o$par[2], rmse = sqrt(o$value / nrow(d)), n_my = nrow(d)) }
fits <- civic |> filter(model_year <= T) |> nest(.by = T) |> mutate(f = map(data, fit1)) |> select(-data) |> unnest(f) |> arrange(T)
cat("== Logistic fit to Civic implicit survivability, by year-end snapshot (model years 1973..T)\n"); print(fits)
# same fit leaving out the youngest ages, where the model-year / calendar-year mismatch dominates
fits5 <- civic |> filter(model_year <= T - 5) |> nest(.by = T) |> mutate(f = map(data, fit1)) |> select(-data) |> unnest(f) |> arrange(T)
cat("\n== Same, model years up to T-5 only\n"); print(fits5)
write_csv(fits |> mutate(set = "all model years") |> bind_rows(fits5 |> mutate(set = "ages 5+")), file.path(out, "civic_logistic_fits_by_snapshot.csv"))

T0 <- 2017L; d17 <- civic |> filter(T == T0, model_year <= T0); f17 <- filter(fits, T == T0)
cat("\n== Civic, year-end 2017: implicit survivability by model year\n"); d17 |> arrange(desc(model_year)) |> transmute(model_year, age, registrations = n, sales = us_sales, implicit = round(100 * implicit, 1), fit = round(100 * logi(age, f17$t0, f17$beta), 1)) |> print(n = 50)
p1 <- ggplot(d17, aes(model_year)) + geom_hline(yintercept = 1, colour = "#70ad47", linewidth = 0.9) +
  geom_line(aes(y = implicit, colour = "Implicit survivability"), linewidth = 0.9) + geom_point(aes(y = implicit, colour = "Implicit survivability"), shape = 15, size = 2) +
  geom_line(aes(y = logi(age, f17$t0, f17$beta), colour = "Logistic fit"), linewidth = 1) +
  scale_x_reverse(breaks = seq(2017, 1973, -4)) + scale_y_continuous(labels = scales::percent, breaks = seq(0, 1.6, 0.2), limits = c(0, 1.6)) +
  scale_colour_manual(values = c("Implicit survivability" = "#5b9bd5", "Logistic fit" = "#ed7d31"), name = NULL) +
  labs(title = "Vehicle survivability (Honda Civic; year-end 2017 registrations)", subtitle = sprintf("Registrations of each model year / U.S. sales in that calendar year.\nLogistic fit: median life t0 = %.1f years, rate = %.2f", f17$t0, f17$beta),
       x = "Model year", y = "Surviving vehicles") + theme_minimal(base_size = 12) + theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold"), legend.position = "right")
ggsave(file.path(fig, "civic_implicit_survivability_2017.png"), p1, width = 9, height = 5, dpi = 200, bg = "white")

# every year-end snapshot, by age
p2 <- ggplot(civic |> filter(model_year <= T, age <= 40), aes(age, implicit, colour = T, group = T)) + geom_hline(yintercept = 1, colour = "grey60") + geom_line(linewidth = 0.6) +
  scale_colour_viridis_c(option = "plasma", end = 0.9, name = "Year-end\nsnapshot", breaks = c(2014, 2017, 2020, 2023, 2025)) + scale_y_continuous(labels = scales::percent, breaks = seq(0, 1.6, 0.2)) +
  labs(title = "Honda Civic implicit survivability by age, each year-end snapshot 2014 to 2025", subtitle = "Registrations of a model year / U.S. sales in that calendar year; age = snapshot year - model year", x = "Age (years)", y = "Registrations / sales") +
  theme_minimal(base_size = 12) + theme(panel.grid.minor = element_blank(), plot.title = element_text(face = "bold"))
ggsave(file.path(fig, "civic_implicit_survivability_by_snapshot.png"), p2, width = 9, height = 5, dpi = 200, bg = "white")

# matrix 1: share of sales still registered, model year x snapshot year
m <- civic |> filter(model_year >= 1988)
p3 <- ggplot(m, aes(factor(T), model_year, fill = pmin(implicit, 1.2))) + geom_tile(colour = "white") + geom_text(aes(label = round(100 * implicit)), size = 2.6) +
  scale_y_reverse(breaks = seq(1988, 2026, 2), expand = c(0, 0)) + scale_fill_viridis_c(option = "mako", direction = -1, begin = 0.15, labels = scales::percent, name = "Registrations /\nsales") +
  labs(title = "Honda Civic: registrations as a share of that year's U.S. sales, model year by year-end snapshot", x = "Year-end snapshot", y = "Model year") +
  theme_minimal(base_size = 11) + theme(panel.grid = element_blank(), plot.title = element_text(face = "bold", size = 11))
ggsave(file.path(fig, "civic_matrix_share_of_sales.png"), p3, width = 9, height = 9.5, dpi = 200, bg = "white")

# matrix 2: annual net survival rate, model year x year-pair, all groups
rt <- cnt |> inner_join(cnt |> mutate(T = T - 1L) |> rename(n2 = n), join_by(vehicle, T, model_year)) |> mutate(rate = n2 / n, age1 = T - model_year, pair = sprintf("%d/%02d", T, (T + 1) %% 100))
write_csv(rt, file.path(out, "annual_rate_matrix_by_vehicle.csv"))
mat <- \(v, lab = TRUE, lo = 1990) { d <- rt |> filter(vehicle %in% v, model_year >= lo, model_year <= T, n >= 500)
  g <- ggplot(d, aes(pair, model_year, fill = pmax(pmin(rate, 1.03), 0.80))) + geom_tile(colour = "white") +
    scale_y_reverse(breaks = seq(lo, 2026, 2), expand = c(0, 0)) + scale_fill_distiller(palette = "RdYlBu", direction = 1, limits = c(0.80, 1.03), labels = scales::percent, name = "Annual net\nsurvival") +
    labs(x = "Year-pair (year-end to year-end)", y = "Model year") + theme_minimal(base_size = 11) + theme(panel.grid = element_blank(), plot.title = element_text(face = "bold", size = 11), axis.text.x = element_text(angle = 45, hjust = 1))
  if (lab) g + geom_text(aes(label = round(100 * rate)), size = 2.5) else g }
ggsave(file.path(fig, "civic_matrix_annual_rate.png"), mat("Honda Civic") + labs(title = "Honda Civic: annual net survival rate (%), model year by year-pair", subtitle = "Count at the second year-end / count at the first. Colour clipped at 80% and 103%."), width = 9, height = 9.5, dpi = 200, bg = "white")
ggsave(file.path(fig, "models_matrix_annual_rate.png"), mat(names(groups), lab = FALSE) + facet_wrap(vars(factor(vehicle, levels = names(groups))), nrow = 2) +
         labs(title = "Annual net survival rate, model year by year-pair, selected models", subtitle = "Colour clipped at 80% and 103%."), width = 15, height = 9, dpi = 170, bg = "white")

# numbers for the write-up
cat("\n== Civic annual rate by year-pair, ages 8-20 pooled (period effect), with all vehicles\n")
rt |> filter(between(age1, 8, 20)) |> summarise(rate = 100 * sum(n2) / sum(n), .by = c(vehicle, pair)) |> pivot_wider(names_from = pair, values_from = rate) |> mutate(across(-vehicle, \(v) round(v, 1))) |> print(width = 200)
cat("\n== Civic annual rate by age, pooled over pairs, by generation (model-year groups)\n")
gen <- \(my) case_when(my <= 1991 ~ "1988-91 (4th)", my <= 1995 ~ "1992-95 (5th)", my <= 2000 ~ "1996-00 (6th)", my <= 2005 ~ "2001-05 (7th)", my <= 2011 ~ "2006-11 (8th)", my <= 2015 ~ "2012-15 (9th)", my <= 2021 ~ "2016-21 (10th)", .default = "2022+ (11th)")
rt |> filter(vehicle == "Honda Civic", model_year >= 1988, between(age1, 2, 30)) |> mutate(g = gen(model_year), band = cut(age1, c(1, 4, 8, 12, 16, 20, 25, 30), labels = c("2-4", "5-8", "9-12", "13-16", "17-20", "21-25", "26-30"))) |>
  summarise(rate = round(100 * sum(n2) / sum(n), 1), .by = c(g, band)) |> pivot_wider(names_from = band, values_from = rate, names_sort = TRUE) |> arrange(g) |> print()
cat("\n== Pooled annual rate by age band, selected models\n")
rt |> filter(between(age1, 2, 30)) |> mutate(band = cut(age1, c(1, 4, 8, 12, 16, 20, 25, 30), labels = c("2-4", "5-8", "9-12", "13-16", "17-20", "21-25", "26-30"))) |>
  summarise(rate = round(100 * sum(n2) / sum(n), 1), .by = c(vehicle, band)) |> pivot_wider(names_from = band, values_from = rate, names_sort = TRUE) |> print()
cat("\n== Civic counts for model years 2010-2013 by snapshot (model-year vs calendar-year mismatch)\n")
civic |> filter(between(model_year, 2009, 2014), T %in% c(2014, 2017, 2020, 2025)) |> transmute(model_year, T, n, us_sales, implicit = round(100 * implicit)) |> pivot_wider(names_from = T, values_from = c(n, implicit)) |> print(width = 200)
cat("\n== Chained cohort survival vs cross-section: Civic, product of pooled annual rates from age 1\n")
ch <- rt |> filter(vehicle == "Honda Civic", between(age1, 1, 35)) |> summarise(rate = sum(n2) / sum(n), .by = age1) |> arrange(age1) |> mutate(chained = cumprod(rate), age = age1 + 1)
ch |> filter(age %in% c(5, 10, 15, 18, 20, 25, 30)) |> left_join(civic |> filter(T == 2017) |> select(age, implicit_2017 = implicit), join_by(age)) |> left_join(civic |> filter(T == 2025) |> select(age, implicit_2025 = implicit), join_by(age)) |>
  transmute(age, chained = round(100 * chained, 1), implicit_2017 = round(100 * implicit_2017, 1), implicit_2025 = round(100 * implicit_2025, 1)) |> print()
cat("median age (chained curve first below 50%):", min(ch$age[ch$chained < 0.5]), "\n")
