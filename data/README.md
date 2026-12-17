# Data

## `raw/` — committed source inputs

| File | Source / provenance | Read by |
|------|--------------------|---------|
| `StateNationalSurvivalRateDifferences19Mar2026NewMethod.xlsx` | Greene/UTK state-vs-national survival-rate & net-import workbook (19 Mar 2026 "NewMethod" version). Its `NetImports` tab is the reference the R pipeline replicates. | `survival.qmd`, Phase 1b (net imports) — current `xlsx_path` |
| `StateNationalSurvivalRateDifferences8Jul20262014to2024.xlsx` | Newer Greene/UTK workbook (8 Jul 2026, 2014–2024). This is the anticipated "July 2026 version" flagged at the top of `survival.qmd`. **Not yet wired in** — integrating it (updating `xlsx_path`, re-running `netimports-validate`, diffing formulas vs the Mar 2026 file) is a pending task, so it's committed here but the code still points at the Mar 2026 file. | not yet (pending validation) |

## `raw/census_state_to_state/` — Census state-to-state migration flows (committed)

U.S. Census Bureau, ACS 1-year **State-to-State Migration Flows** tables, downloaded
unmodified on 14 Oct 2026 from
<https://www.census.gov/data/tables/time-series/demo/geographic-mobility/state-to-state-migration.html>.
Read by `population_migration.qmd`.

| File | ACS year | Notes |
|------|----------|-------|
| `State_to_State_Migrations_Table_2014.xls` … `_2019.xls` | 2014–2019 | wide matrix, two header blocks |
| `State_to_State_Migrations_Table_2021.xls` | 2021 | same layout |
| `State_to_State_Migration_Table_2022_T13_updated_2024_06_27.xlsx` | 2022 | Census re-release correcting a Connecticut processing error |
| `State_to_State_Migration_Table_2023_T13.xlsx` | 2023 | wide matrix, single header block |
| `State_to_State_Migration_Table_2024_T13.xlsx` | 2024 | long format + supplemental total sheets; 285 small cells suppressed ("N") |

No ACS 2020 table exists (standard 2020 1-year estimates were not released), and ACS
2025 was not yet published at download time.

## `raw/` — auxiliary spreadsheets (committed, not read by the pipeline)

These are reference/supporting spreadsheets kept for provenance. They are **not**
read by `survival.qmd` (no code references them):

| File | What it is |
|------|-----------|
| `FittedLogisticSurvival.xlsx` | Fitted logistic survival-curve parameters/values. |
| `StateSurvivalCurvesCars.xlsx` | State-level survival curves for cars. |
| `turnover and sales.xlsx` | Vehicle turnover and sales figures (2023). |

## External inputs — NOT in this repo

These are large and/or restricted and live outside the repo:

| File pattern | What it is | Where it's expected |
|--------------|-----------|---------------------|
| `exp_<year>_stock_interim.csv` (2014–2025) | Annual Experian Vehicles-in-Operation (VIO) snapshots: stock by state × vehicle type × model year. | Local path `from eagle/experian/` (set the `directory` / path variable near the top of `survival.qmd` Phase 1). |
| `exp_2024_stock_interim_alt_file.csv` | Year-end 2024 replacement built from the second zip-level 2024 Q4 file (with make and model; the Velocity 2024Q4 snapshot), used when `snapshot_2024 <- "alt_file"` in `survival.qmd` (the default since 2026-12-08). Whole vehicles, valid at county level. | Same local folder; built by `kestrel/velocity_2024q4_6_interim_from_alt_file.R`. |
| `exp_2024_stock_interim_velocity.csv` | Earlier year-end 2024 replacement, estimated from the Experian Velocity 2024Q4 extract (no make or model), used when `snapshot_2024 <- "velocity"`. Counts are estimates (not whole numbers); valid at state level. | Same local folder; built by `kestrel/velocity_2024q4_1_crosstab.R` and `kestrel/velocity_2024q4_2_build.R`. |

To reproduce the analysis you need the Experian interim CSVs on your machine and the
path variable in `survival.qmd` pointed at them.

## Vehicle scope versus the ADOPT trends explorer (2026-12-09)

This survival analysis and the sibling ADOPT attribute trends explorer use
**different** rules to identify their light-duty populations.

Survival preparation uses the make/model dictionary
`segment_make_model_full_dictionary_2026.csv` (`YipTEMPOClass`, in the external
`tempo-data/preprocessing/ldv-experian/` checkout), with
[`raw/class_name_overrides.csv`](raw/class_name_overrides.csv) applied by name
and, where specified, model year. See the
[2024 alternative-file preparation](../kestrel/velocity_2024q4_6_interim_from_alt_file.R)
and [repairs to other interim files](../kestrel/rename_fix_apply.R).
Older interim files also have dictionary/class repairs.
[`survival.qmd`](../survival.qmd) maps `Compact` and `Midsize` to Car,
`SUV` to SUV, and `Pickup` to Pickup. Other classes, including `CLT_2b`,
`exclude`, and unmatched values, have no `VehicleClass` and are omitted by
analyses requiring a nonmissing analysis class. They can still exist in the
interim stock files. Renamed-model repairs address classification consistency
across snapshots; this is not a fresh per-record GVWR cutoff.

In contrast, ADOPT's `experian-msrp/03_join_msrp_attributes.R` derives a
`heavy_duty` flag primarily from GVWR/GVW information (generally Class 2b+,
above 8,500 lb), with a model-name fallback when the class is unknown.
Strong EPA matches with GVWR <=10,000 lb are exempted; the implementation
also treats missing GVWR as zero for that exemption. ADOPT's
`10_trends_explorer.R` removes flagged rows before embedding data, so all
explorer metrics, registration-share denominators and downloads exclude them.
The master attribute CSV retains them, and this explorer filter does not
automatically apply to other ADOPT products.

| Verified model example | Survival scope | ADOPT explorer scope |
|------------------------|----------------|----------------------|
| Chevrolet Express 1500 | `CLT_2b`: excluded | Retains 14 attribute rows |
| GMC Savana 1500 | Override to `CLT_2b`: excluded (dictionary alone says Pickup) | Retains 3 rows |
| Ford E150 Vans | `CLT_2b`: excluded | Retains 23 rows, excludes 2 |
| Dodge B150 Ram Van | SUV: retained | Retained |
| F-150 Lightning / Rivian R1S | Pickup / SUV: retained | Retained |

Examples reflect the local inputs inspected on 2026-12-09, not universal
rules for all vintages. Neither the model-family dictionary nor ADOPT's flag
should be treated as an interchangeable regulatory definition. Aligning the
populations would require a dictionary-plus-overrides crosswalk and discrepancy
audit, not ad hoc model-name patches. This note does not change either pipeline.

See the [ADOPT comparison notes](../../adopt/adopt-validation/experian-msrp/README.md#heavy-duty-scope-versus-the-survival-analysis-2026-12-09)
in a sibling checkout for implementation details.

## Generated files (git-ignored)

Everything else that lands in this folder — `pipeline_*_survival_*.csv`,
`national_14to25_survival.csv`, `state_14to25_survival.csv`, `greene_intermediate.csv`,
`net_imports_long.csv`, `net_imports_summary.csv`, etc. — is **written by
`survival.qmd`** and is git-ignored. It is regenerated by rendering the document, so it
is not versioned here.
