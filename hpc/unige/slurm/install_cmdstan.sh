#!/bin/bash
#SBATCH --job-name=install_cmdstan
#SBATCH --output=logs/%x_%j.log
#SBATCH --partition=shared-cpu
#SBATCH --time=02:00:00
#SBATCH --mem=8G
#SBATCH -c 4
# Build CmdStan 2.34.0 (the version run_stan_model.R asks for) into ~/.cmdstan.
# Compute nodes have no internet, so download the release on the login node first:
#   mkdir -p ~/.cmdstan && curl -L -o ~/.cmdstan/cmdstan-2.34.0.tar.gz \
#     https://github.com/stan-dev/cmdstan/releases/download/v2.34.0/cmdstan-2.34.0.tar.gz
# Usage: sbatch hpc/unige/slurm/install_cmdstan.sh
set -euo pipefail
CMP_REPO="${CMP_REPO:-${SLURM_SUBMIT_DIR:-$(cd "$(dirname "$(readlink -f "$0")")/../../.." && pwd)}}"
if [[ ! -f "$CMP_REPO/hpc/unige/env.sh" ]]; then
  echo "Cannot find hpc/unige/env.sh under $CMP_REPO: submit from the repository root or export CMP_REPO" >&2
  exit 1
fi
source "$CMP_REPO/hpc/unige/env.sh"
RELEASE="${CMDSTAN_RELEASE:-$HOME/.cmdstan/cmdstan-2.34.0.tar.gz}"
[[ -f "$RELEASE" ]] || { echo "Download $RELEASE on the login node first (see the top of this script)" >&2; exit 1; }
Rscript -e "cmdstanr::install_cmdstan(release_file = '$RELEASE', cores = 4, overwrite = TRUE)"
Rscript -e 'cat("CmdStan:", cmdstanr::cmdstan_path(), "\n")'
