#!/bin/bash
#SBATCH --job-name=scaling_report
#SBATCH --output=logs/%x_%j.log
#SBATCH --partition=shared-cpu
#SBATCH --time=02:00:00
#SBATCH --mem=16G
#SBATCH -c 1
# One html report per country from the saved scaling outputs (step 7 of set_parameters.R).
# Usage: sbatch hpc/unige/slurm/scaling_report.sh CONFIG_DIR
#   CONFIG_DIR  folder holding only the configs that were run (one reporting scenario)
# Reads Analysis/output/scaling, writes Analysis/output/scaling_reports (in this checkout).
set -euo pipefail
CMP_REPO="${CMP_REPO:-${SLURM_SUBMIT_DIR:-$(cd "$(dirname "$(readlink -f "$0")")/../../.." && pwd)}}"
if [[ ! -f "$CMP_REPO/hpc/unige/env.sh" ]]; then
  echo "Cannot find hpc/unige/env.sh under $CMP_REPO: submit from the repository root or export CMP_REPO" >&2
  exit 1
fi
source "$CMP_REPO/hpc/unige/env.sh"
CONFIG_DIR=$(readlink -f "${1:?config folder}")
# rmarkdown needs pandoc
if ! command -v pandoc >/dev/null 2>&1 && command -v module >/dev/null 2>&1; then
  module load Pandoc >/dev/null 2>&1 || echo "No pandoc: check 'module spider pandoc'" >&2
fi
cd "$CMP_REPO"
Rscript Analysis/R/generate_scaling_report.R -d "$CONFIG_DIR"
