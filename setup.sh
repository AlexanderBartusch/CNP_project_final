#!/usr/bin/env bash
# setup.sh -- sets up the software for this repository (tested in revision 1, December 2026):
#   1. a Python 3.13 virtual environment in .venv with the packages of requirements.txt
#   2. the R packages in the tested versions (install_R_packages.R; requires R 4.5.3)
# Linux/macOS: run in a terminal. Windows: run in Git Bash (installed with Git for Windows).
# Run once from the repository root: bash setup.sh
# Then run the analyses with: bash run_from_preprocessed.sh (uses .venv itself)
set -euo pipefail
cd "$(dirname "$0")"

# --- find Python 3.13 (python3.13 on Linux/macOS, "py -3.13" on Windows) ---
if [ -n "${PYTHON:-}" ]; then PY=("$PYTHON")             # PYTHON=/path/to/python bash setup.sh
elif command -v python3.13 >/dev/null 2>&1; then PY=(python3.13)
elif command -v py >/dev/null 2>&1; then PY=(py -3.13)
else echo "Python 3.13 not found. Install it from https://www.python.org or set PYTHON=/path/to/python"; exit 1; fi
"${PY[@]}" -c 'import sys; assert sys.version_info[:2] == (3, 13), sys.version' \
  || { echo "Python 3.13 is required (found: $("${PY[@]}" --version 2>&1))"; exit 1; }

# --- find Rscript (on Windows often not on the PATH) ---
source ./find_rscript.sh

echo "== Python environment (.venv)"
"${PY[@]}" -m venv .venv
if [ -x .venv/bin/python ]; then VPY=.venv/bin/python; else VPY=.venv/Scripts/python.exe; fi   # Linux/macOS vs Windows
"$VPY" -m pip install --upgrade pip
"$VPY" -m pip install -r requirements.txt

echo "== R packages"
"$RSCRIPT" install_R_packages.R

echo "Setup done. Run the analyses with: bash run_from_preprocessed.sh"
