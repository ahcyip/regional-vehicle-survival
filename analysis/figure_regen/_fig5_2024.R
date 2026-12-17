# Observed curves of the TRB paper's Figure 5 (state net survival rates by age, ages 2-35,
# for 2020 and 2025, by vehicle class), from two sets of pipeline CSVs drawn over each other.
#
# Usage: Rscript make_paper_fig5_observed.R <before_data_dir> <after_data_dir> <out_dir>
#
# The paper names a year-pair by its second year, so 2020 is 2019/20 and 2025 is 2024/25.
# The predicted (red) curves of Figure 5 and all of Figure 4 come from the machine-learning
# model, which is not in this repository, so they are not re-drawn here.

suppressPackageStartupMessages({
  library(tidyverse)
  library(geofacet)
})

args <- commandArgs(trailingOnly = TRUE)
dirs <- c(`Delivered 2024 file` = args[1], `Velocity-based 2024 file` = args[2])
out_dir <- args[3]
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

pairs <- c(`2020` = 20192020, `2025` = 20242025)
class_labels <- c(Car = "Passenger cars", SUV = "SUVs and vans", Pickup = "Pickups")

observed <- imap(dirs, \(d, nm) {
  read_csv(file.path(d, "pipeline_state_survival_14to25.csv"), show_col_types = FALSE) |>
    filter(year_pair %in% pairs, !is.na(VehicleClass), Age1 >= 2, Age1 <= 35) |>
    transmute(data = nm,
              year = names(pairs)[match(year_pair, pairs)],
              state_name = str_replace(state_name, "District Of Columbia", "District of Columbia"),
              VehicleClass, Age1, survival)
}) |>
  list_rbind() |>
  mutate(data = factor(data, levels = names(dirs)))

panel <- function(vc, yr) {
  d <- observed |> filter(VehicleClass == vc, year == yr)
  ggplot(d, aes(Age1, survival, colour = data, linewidth = data)) +
    geom_line() +
    scale_colour_manual(values = c(`Delivered 2024 file` = "#D55E00", `Velocity-based 2024 file` = "#0072B2"), name = NULL) +
    scale_linewidth_manual(values = c(`Delivered 2024 file` = 0.9, `Velocity-based 2024 file` = 0.45), name = NULL) +
    scale_x_continuous(breaks = c(10, 20, 30)) +
    coord_cartesian(ylim = c(0.6, 1.2)) +
    facet_geo(~state_name, grid = "us_state_grid1", label = "code") +
    labs(title = paste0(class_labels[vc], ", ", yr, ": observed state net survival rates, ages 2-35"),
         x = "Vehicle age", y = "Year-to-year net survival rate") +
    theme_minimal(base_size = 9) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major = element_line(linewidth = 0.2),
          strip.text = element_text(size = 7, margin = margin(1, 0, 1, 0)),
          axis.text = element_text(size = 5.5),
          legend.position = "bottom",
          plot.title = element_text(size = 11, hjust = 0.5),
          plot.background = element_rect(fill = "white", colour = NA))
}

for (vc in names(class_labels)) {
  for (yr in names(pairs)) {
    ggsave(file.path(out_dir, paste0("paper_fig5_observed_", str_to_lower(vc), "_", yr, ".png")),
           panel(vc, yr), width = 8.2, height = 5.8, dpi = 200)
  }
}

# how far the observed rates moved, ages 2-22 (the range the models are fitted on)
change <- observed |>
  pivot_wider(names_from = data, values_from = survival) |>
  mutate(diff = `Velocity-based 2024 file` - `Delivered 2024 file`)
change |>
  filter(Age1 <= 22) |>
  summarise(mean_abs_diff = mean(abs(diff), na.rm = TRUE),
            max_abs_diff = max(abs(diff), na.rm = TRUE),
            state_of_max = state_name[which.max(abs(diff))],
            age_of_max = Age1[which.max(abs(diff))],
            n_over_0.01 = sum(abs(diff) > 0.01, na.rm = TRUE),
            n = sum(!is.na(diff)),
            .by = c(year, VehicleClass)) |>
  arrange(year, VehicleClass) |>
  write_csv(file.path(out_dir, "paper_fig5_observed_change_ages2to22.csv"))
write_csv(change, file.path(out_dir, "paper_fig5_observed_before_after.csv"))
message("saved Figure 5 observed curves to ", out_dir)
