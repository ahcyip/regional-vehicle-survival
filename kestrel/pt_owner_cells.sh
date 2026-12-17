#!/bin/bash
#SBATCH --account=tempo
#SBATCH --qos=normal
#SBATCH --time=01:00:00
#SBATCH --nodes=1
#SBATCH --mem=220G
#SBATCH --job-name=pt_owner
#SBATCH --output=/home/ayip/viod_reports/pt_owner_fix/pt_owner_%j.log
# County-level owner-flag and plug-in tables from each raw year-end file (pt_owner_cells.R),
# four years at a time on one node.
set -uo pipefail
out=~/viod_reports/pt_owner_fix
mkdir -p "$out"
cd ~/regional-vehicle-survival/kestrel
export PT_THREADS=24
years="${*:-2014 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 2025}"
date
echo $years | tr ' ' '\n' | xargs -P 4 -I{} bash -c \
  'R_LIBS_USER=~/R/tempo-r-new-extra ~/.conda-envs/tempo-r-new/bin/Rscript pt_owner_cells.R {} > '"$out"'/cells_{}.log 2>&1; echo "{} exit $?"'
date
ls -la "$out"
