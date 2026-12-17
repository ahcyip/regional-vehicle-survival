#!/bin/bash
#SBATCH --account=tempo
#SBATCH --qos=normal
#SBATCH --time=01:00:00
#SBATCH --nodes=1
#SBATCH --mem=220G
#SBATCH --job-name=sales_rebuild
#SBATCH --output=/home/ayip/viod_reports/sales_rebuild/sales_rebuild_%j.log
# Rebuild the "sales + MMA" files from each raw year-end file (sales_mma_rebuild.R), four years at a time.
set -uo pipefail
root=~/viod_reports/sales_rebuild
mkdir -p "$root/out"
cd ~/regional-vehicle-survival/kestrel
export PT_THREADS=24
years="${*:-2014 2015 2016 2017 2018 2019 2020 2021 2022 2023 2024 2025}"
date
echo $years | tr ' ' '\n' | xargs -P 4 -I{} bash -c \
  'R_LIBS_USER=~/R/tempo-r-new-extra ~/.conda-envs/tempo-r-new/bin/Rscript sales_mma_rebuild.R {} > '"$root"'/out/rebuild_{}.log 2>&1; echo "{} exit $?"'
date
