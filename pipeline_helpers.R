# Helpers for execution from an extracted repository root.
nfhs_check_root <- function() {
  stopifnot(file.exists("NFHS6_Health_Transition.Rproj"),
    file.exists("data/raw/NFHS6_Master_Dataset.xlsx"),
    file.exists("data/reference/indicator_dictionary_v2.csv"))
}
nfhs_map_enabled <- function() {
  identical(Sys.getenv("NFHS6_INCLUDE_MAP"), "1") ||
    "--with-map" %in% commandArgs(trailingOnly = TRUE)
}
nfhs_check_boundary <- function() {
  needed <- file.path("data/spatial", paste0("India_State_Boundary.", c("shp","shx","dbf","prj")))
  if (!all(file.exists(needed))) stop("Optional map requested but boundary input is incomplete: ",
    paste(needed[!file.exists(needed)], collapse = ", "), call. = FALSE)
}
nfhs_run_script <- function(path) {
  stopifnot(file.exists(path))
  # Each stage gets a fresh interpreter. Script 08 sources its own prerequisites.
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  if (!file.exists(rscript)) stop("Cannot find Rscript.")
  message("\n--- Running ", path, " ---")
  status <- system2(rscript, args = c("--no-save", "--no-restore", shQuote(path)))
  if (!identical(as.integer(status), 0L)) stop("Stage failed: ", path, " (exit ", status, ")", call. = FALSE)
  invisible(status)
}
