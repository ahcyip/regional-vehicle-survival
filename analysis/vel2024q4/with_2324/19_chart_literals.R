suppressPackageStartupMessages(library(tidyverse))
new <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/est net flows"
# Since 2026-12-09 the current report outputs are split: net-flow outputs in est net flows/, the others
# (makemodel/, cohort/, survival by powertrain in ev/) in docs/figures/. cur() finds a file in either place.
FIG <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/docs/figures"
cur <- function(...) { a <- file.path(new, ...); b <- file.path(FIG, ...); if (!file.exists(a) && file.exists(b)) b else a }
ls_cur <- function(d, ...) union(list.files(file.path(new, d), ...), list.files(file.path(FIG, d), ...))
m <- read_csv(cur("makemodel/mm_survival_all_models.csv"), show_col_types = FALSE, guess_max = 1e5)
cat(sprintf("%s %s %s %.4f\n", c("500E", "LEAF", "AVALON", "F-150"), "", "", map_dbl(list(c("FIAT","500E","BEV"), c("NISSAN","LEAF","BEV"), c("TOYOTA","AVALON","ICE"), c("FORD","F-150","ICE")),
    \(k) m$cum_survival[m$make == k[1] & m$model == k[2] & m$powertrain == k[3] & m$age_reached == 10])))
b <- read_csv("chart1_rows.csv", show_col_types = FALSE)
old_order <- b |> mutate(o = if_else(age == 1, 0L, match(pt, c("BEV", "HEV", "ICE", "PHEV"))), o1 = if_else(age == 1, match(pt, c("ICE", "HEV", "PHEV", "BEV")), 0L)) |> arrange(o, o1, age)
fmt <- function(v) { s <- formatC(v, format = "f", digits = 4); s <- sub("0+$", "", s); sub("[.]$", ".0", s) }
cat("CHART1 ", paste0("{pt:'", old_order$pt, "',age:", old_order$age, ",cum:", fmt(old_order$cum), "}", collapse = ","), "\n", sep = "")
c2 <- read_csv("draft_chart2_rows.csv", show_col_types = FALSE)
cat("CHART2 ", paste0("{name:'", c2$name, "',pt:'", c2$pt, "',c10:", formatC(c2$c10, format = "f", digits = 3), "}", collapse = ","), "\n", sep = "")
cat("all vehicles at 10:", read_csv(cur("makemodel/benchmark_survival.csv"), show_col_types = FALSE) |> filter(series == "All vehicles", age_reached == 10) |> pull(cum_survival), "\n")
g <- read_csv(cur("makemodel/generation_summary.csv"), show_col_types = FALSE)
g |> filter(!is.na(left_at_5), !str_detect(set, "by generation$|X5")) |> transmute(set, gen, l5 = sprintf("%.4f", left_at_5)) |> print(n = 30)
g |> filter(str_detect(set, "by generation$")) |> transmute(gen, l5 = sprintf("%.4f", left_at_5)) |> print()
