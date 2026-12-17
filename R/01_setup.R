# Dependency preflight and output folders (no automatic installation).
# Run from the project root. No analytical settings are changed.
nfhs_core_packages <- c(
  "here", "fs", "readxl", "dplyr", "tidyr", "purrr", "stringr",
  "tibble", "readr", "ggplot2", "psych", "corrplot", "factoextra",
  "cluster", "fpc", "mclust", "ggrepel", "scales", "caret", "forcats",
  "clue", "officer", "flextable", "png", "ggalluvial"
)
nfhs_all_packages <- c(nfhs_core_packages, "sf")
nfhs_require_packages <- function(include_map = FALSE) {
  pkgs <- if (include_map) nfhs_all_packages else nfhs_core_packages
  missing <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) {
    stop("Missing packages: ", paste(missing, collapse = ", "),
      "\nRestore renv.lock (if provided), or install explicitly using install.packages(c(",
      paste(sprintf('"%s"', missing), collapse = ", "), ")).", call. = FALSE)
  }
  invisible(pkgs)
}
nfhs_make_folders <- function() {
  folders <- c("data/processed", "data/spatial", "outputs/tables",
    "outputs/figures", "outputs/maps", "outputs/supplementary",
    "outputs/clusters", "outputs/manuscript", "logs")
  for (d in folders) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  invisible(folders)
}
