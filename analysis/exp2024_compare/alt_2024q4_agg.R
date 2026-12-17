# Aggregate the alternative 2024Q4 file (NREL_EVD_US_ZipCode_2024Q4_with_fuel_economy_data.csv, VIO only, received 2026-12-07)
# to the same cells as viod_agg.csv, plus national make/model cells, county totals and file-level checks.
# Usage: Rscript alt_2024q4_agg.R <csv> <out_dir>
suppressPackageStartupMessages({library(DBI); library(duckdb)})
args <- commandArgs(trailingOnly = TRUE)
csv <- args[1]; out <- args[2]
con <- dbConnect(duckdb())
invisible(dbExecute(con, "SET threads = 8"))
invisible(dbExecute(con, "SET memory_limit = '20GB'"))
invisible(dbExecute(con, "SET preserve_insertion_order = false"))
invisible(dbExecute(con, sprintf(
  "CREATE VIEW v AS SELECT * FROM read_csv('%s', header = true, all_varchar = true, delim = ',', quote = '\"', null_padding = true, strict_mode = false)", csv)))
q <- function(sql) dbGetQuery(con, sql)
w <- function(sql, f) invisible(dbExecute(con, sprintf("COPY (%s) TO '%s' (HEADER, DELIMITER ',')", sql, file.path(out, f))))

cat("== columns\n"); print(q("DESCRIBE v")$column_name)
cat("\n== rows, vehicles, rows with a non-numeric vehicle_count or model_year\n")
print(q("SELECT count(*) AS n_rows, sum(TRY_CAST(trim(vehicle_count) AS BIGINT)) AS vehicles,
         sum(CASE WHEN TRY_CAST(trim(vehicle_count) AS BIGINT) IS NULL THEN 1 ELSE 0 END) AS bad_count,
         sum(CASE WHEN TRY_CAST(trim(model_year) AS INTEGER) IS NULL THEN 1 ELSE 0 END) AS bad_my FROM v"))
cat("\n== odd rows (non-numeric count)\n")
print(q("SELECT * FROM v WHERE TRY_CAST(trim(vehicle_count) AS BIGINT) IS NULL LIMIT 5"))
cat("\n== is anything space-padded?\n")
print(q("SELECT sum(CASE WHEN zip_code <> trim(zip_code) THEN 1 ELSE 0 END) AS zip_padded,
         sum(CASE WHEN state_name <> trim(state_name) THEN 1 ELSE 0 END) AS state_padded,
         sum(CASE WHEN state_name IS NULL OR trim(state_name) = '' THEN TRY_CAST(trim(vehicle_count) AS BIGINT) ELSE 0 END) AS blank_state_vehicles FROM v"))

base <- "FROM v WHERE TRY_CAST(trim(vehicle_count) AS BIGINT) IS NOT NULL"
w(paste("SELECT '2024Q4alt' AS snapshot, trim(state_name) AS state_name, trim(category) AS category, trim(segmentation) AS segmentation,
         trim(gvw_class) AS gvw_class, trim(fuel_type_group) AS fuel_type_group, TRY_CAST(trim(model_year) AS INTEGER) AS model_year,
         trim(ind_org_type) AS ind_org_type, trim(fleet_type) AS fleet_type, sum(CAST(trim(vehicle_count) AS BIGINT)) AS vehicles,
         sum(CASE WHEN lower(body_style) LIKE '%wagon%' THEN CAST(trim(vehicle_count) AS BIGINT) ELSE 0 END) AS wagons, count(*) AS n_rows", base,
        "GROUP BY ALL"), "evd_2024Q4alt_agg.csv")
w(paste("SELECT trim(make) AS make, trim(model) AS model, TRY_CAST(trim(model_year) AS INTEGER) AS model_year, trim(fuel_type_group) AS fuel_type_group,
         trim(category) AS category, trim(segmentation) AS segmentation, sum(CAST(trim(vehicle_count) AS BIGINT)) AS vehicles, count(*) AS n_rows", base,
        "GROUP BY ALL"), "evd_2024Q4alt_mm_national.csv")
w(paste("SELECT trim(state_name) AS state_name, trim(county_name) AS county_name, sum(CAST(trim(vehicle_count) AS BIGINT)) AS vehicles,
         count(DISTINCT trim(zip_code)) AS zips, count(*) AS n_rows", base, "GROUP BY ALL"), "evd_2024Q4alt_county_totals.csv")
w(paste("SELECT trim(state_name) AS state_name, trim(make) AS make, trim(model) AS model, TRY_CAST(trim(model_year) AS INTEGER) AS model_year,
         trim(fuel_type_group) AS fuel_type_group, trim(ind_org_type) AS ind_org_type, sum(CAST(trim(vehicle_count) AS BIGINT)) AS vehicles", base,
        "GROUP BY ALL"), "evd_2024Q4alt_state_mm.csv")
cat("\n== by model year (latest 6) and total\n")
print(q(paste("SELECT TRY_CAST(trim(model_year) AS INTEGER) AS model_year, sum(CAST(trim(vehicle_count) AS BIGINT)) AS vehicles", base,
              "GROUP BY ALL ORDER BY model_year DESC LIMIT 6")))
dbDisconnect(con, shutdown = TRUE)
cat("DONE\n")
