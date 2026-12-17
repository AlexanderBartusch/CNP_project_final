# install_R_packages.R -- installs the R packages needed for the R scripts r04 to r09
# (and, optionally, r_01 of step C). Called by setup.sh; can also be run alone:
#   Rscript install_R_packages.R
# Packages that are already installed are not changed. Missing packages are installed from CRAN
# (ready-built on Windows and macOS). On Fedora, install them ready-built with dnf instead (see readme.md).
# At the end, the installed versions are compared with the versions tested in revision 1 (R 4.5.3).

install_step_C <- FALSE   # TRUE: also install exactextractr, terra and sf for r_01 (step C)
repos <- "https://cloud.r-project.org"

tested <- c(ggplot2 = "4.0.3", tidyverse = "2.0.0", ggtern = "4.0.0",
            cowplot = "1.2.0", gridExtra = "2.3", maps = "3.4.4", svglite = "2.2.2")
pkgs <- names(tested)
if (install_step_C) pkgs <- c(pkgs, "exactextractr", "terra", "sf")

missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  message("Installing: ", paste(missing, collapse = ", "))
  install.packages(missing, repos = repos)
}

message("\nR ", getRversion(), " (tested: 4.5.3)")
ok <- TRUE
for (p in names(tested)) {
  have <- tryCatch(as.character(packageVersion(p)), error = function(e) NA)
  if (is.na(have)) { message("  ", p, ": NOT INSTALLED"); ok <- FALSE; next }
  message(sprintf("  %-10s %-8s (tested: %s)%s", p, have, tested[[p]],
                  if (have != tested[[p]]) "  <- different version" else ""))
}
if (!ok) stop("Some R packages could not be installed, see the messages above.")
message("Different versions usually give the same results; if a script fails, install the tested versions.")
