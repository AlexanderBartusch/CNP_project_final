"""Check the Windows path-length fix in the notebooks of run_from_preprocessed.sh.

Mimics a clone in a deep folder (the location where the error was first seen) and
writes every output file of the pipeline (listed in windows_path_files.txt) as an
empty file from the notebook folders, in two ways:
  old: relative paths such as ../../../output_data/...   (expected to fail on Windows)
  new: ROOT = os.path.abspath('../../..'), then f'{ROOT}/output_data/...'
Exit code 0 only if every "new" write succeeds and at least one "old" write fails
(the failing "old" writes show that the 260-character limit is active on the test machine).
"""
import os
import sys
from pathlib import Path

BASE = Path(sys.argv[1] if len(sys.argv) > 1 else
            r"C:\Users\alexd\Documents\TUDresden_Hydrobiologie\CNP_paper\CNP_project_final")
FILES = Path(__file__).with_name("windows_path_files.txt").read_text().split()
# notebook folders used by run_from_preprocessed.sh and their way up to the repository root
NOTEBOOK_DIRS = {"python/STEP_C_aggregate_data_by_catchments": "../..",
                 "python/STEP_D_ML_analysis/2_feature_analysis": "../../.."}


def write(path):
    try:
        os.makedirs(os.path.dirname(path), exist_ok=True)
        with open(path, "wb"):
            pass
        return None
    except OSError as e:
        return f"{type(e).__name__}: {e.strerror}"


failures = {"old": [], "new": []}
for nb_dir, up in NOTEBOOK_DIRS.items():
    cwd = BASE / nb_dir
    cwd.mkdir(parents=True, exist_ok=True)
    os.chdir(cwd)
    root = os.path.abspath(up)
    for rel in FILES:
        for mode, path in (("old", f"{up}/{rel}"), ("new", f"{root}/{rel}")):
            err = write(path)
            if err:
                failures[mode].append((nb_dir, len(str(cwd)) + 1 + len(path), rel, err))

print(f"repository root: {BASE} ({len(str(BASE))} characters)")
print(f"files: {len(FILES)} x {len(NOTEBOOK_DIRS)} notebook folders")
for mode in ("old", "new"):
    print(f"\n{mode}: {len(failures[mode])} failed writes")
    for nb_dir, n, rel, err in failures[mode][:20]:
        print(f"  [{n} chars] {nb_dir} -> {rel}: {err}")
longest = max(len(str(BASE)) + 1 + len(f) for f in FILES)
print(f"\nlongest absolute path with the fix: {longest} characters")

if failures["new"]:
    sys.exit("FAIL: writes with absolute ROOT paths failed")
if not failures["old"]:
    sys.exit("INCONCLUSIVE: no old-style write failed, so the path limit is not active here")
print("OK: old-style paths fail, absolute ROOT paths work")
