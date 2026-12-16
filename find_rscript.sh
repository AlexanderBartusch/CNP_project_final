# find_rscript.sh -- sourced by setup.sh and run_from_preprocessed.sh; sets RSCRIPT.
# Uses Rscript from the PATH, otherwise the newest R in the default Windows install folder.
# Other location: RSCRIPT=/path/to/Rscript bash setup.sh
if [ -z "${RSCRIPT:-}" ]; then
  if command -v Rscript >/dev/null 2>&1; then
    RSCRIPT=Rscript
  else
    RSCRIPT="$(ls -d "/c/Program Files/R"/R-*/bin/Rscript.exe 2>/dev/null | sort -V | tail -n 1)"
  fi
fi
[ -n "$RSCRIPT" ] || { echo "R not found. Install R 4.5.3 from https://cran.r-project.org or set RSCRIPT=/path/to/Rscript"; exit 1; }
