# analysis/

One-off data builds and checks. Each folder holds its scripts next to the working data, logs and
outputs they produced. Git tracks the scripts and notes only; everything else here is ignored
because it is large or holds Experian registration counts.

| Folder | What it is |
|---|---|
| `rename_fix/` | Repair of vehicle type for renamed models: scans, corrected files, data before and after |
| `vel2024q4/` | Year-end 2024 replacement (Velocity-based estimate, then the second Experian 2024 Q4 file), comparison runs and report snapshots |
| `exp2024_compare/` | Comparison of the 2024 files (delivered, Velocity, second file) |
| `viod/` | Zip-level work: `mm_panel/` (national make/model panel read by `makemodel_survival.qmd` and `cohort_survival.qmd`), `class_fix/`, the 2024Q4 to 2025Q4 decomposition and its reports |
| `anomaly_check/` | Screen for state-year coverage breaks |
| `yearpair_review/` | Review of year-pairs and averaging windows |
| `figure_regen/` | Superseded paper and deck figure sets, kept as inputs of the comparison decks |
| `pt_owner_fix/` | Consistency repair of the interim stock files (2026-12-11): county codes, consistent powertrain, estimated owner-type re-coding of 2014-2016; checks before and after. Scripts `kestrel/pt_owner_cells.R` and `kestrel/pt_owner_fix_apply.R` |

Current figures are in `docs/figures/`; net-flow outputs are in `est net flows/`.

These folders were moved here from `est net flows/` on 2026-12-09 (`reorg_2026-12-09_manifest.csv`
lists every move). Paths inside the scripts were rewritten to the new locations at the same time;
the scripts are records of work done and have not been re-run since.
