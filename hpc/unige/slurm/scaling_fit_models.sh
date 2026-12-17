#!/bin/bash
#SBATCH --job-name=scaling_fit_models
#SBATCH --output=logs/%x_%j.log
#SBATCH --partition=shared-cpu
#SBATCH --time=12:00:00
#SBATCH --mem=16G
#SBATCH -c 4
# Fit the four Bayesian models of the scaling (age, test positivity, facility CFR,
# facility proportion of deaths) once for the whole team.
# Usage: sbatch hpc/unige/slurm/scaling_fit_models.sh [--force_refit TRUE]
# Reads  $CHOLERA_SCALING_INPUT_DIR/data and the models config $CHOLERA_SCALING_CONFIG
#        (defaults are used if that file does not exist).
# Writes $CHOLERA_SCALING_INPUT_DIR/fits (shared; a refit overwrites the fits for everyone).
# A fit whose data, settings and Stan file have not changed is skipped.
set -euo pipefail
# sbatch runs a copy of this script from /var/spool/slurmd, so find the
# repository from the submission directory (submit from the repository root);
# with plain `bash`, from this file's location.
CMP_REPO="${CMP_REPO:-${SLURM_SUBMIT_DIR:-$(cd "$(dirname "$(readlink -f "$0")")/../../.." && pwd)}}"
if [[ ! -f "$CMP_REPO/hpc/unige/env.sh" ]]; then
  echo "Cannot find hpc/unige/env.sh under $CMP_REPO: submit from the repository root or export CMP_REPO" >&2
  exit 1
fi
source "$CMP_REPO/hpc/unige/env.sh"
umask 007   # the fits stay readable and writable by the project group
if [[ ! -d "$CHOLERA_SCALING_INPUT_DIR/data" ]]; then
  echo "No scaling data in $CHOLERA_SCALING_INPUT_DIR/data" >&2
  exit 1
fi
mkdir -p "$CHOLERA_SCALING_INPUT_DIR/fits"
echo "Scaling inputs: $CHOLERA_SCALING_INPUT_DIR"
echo "Models config:  $CHOLERA_SCALING_CONFIG $([[ -f "$CHOLERA_SCALING_CONFIG" ]] || echo '(missing: defaults)')"
cd "$CMP_REPO"
Rscript Analysis/R/fit_all_scaling_models.R "$@"
