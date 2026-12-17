# Run from a freshly extracted repository, not the original analysis folder.
# Default = complete statistical analysis + supplementary reporting, without map.
source("pipeline_helpers.R", encoding = "UTF-8")
source("R/01_setup.R", encoding = "UTF-8")
nfhs_check_root()
nfhs_include_map <- nfhs_map_enabled()
nfhs_require_packages(nfhs_include_map)
if (nfhs_include_map) nfhs_check_boundary()
nfhs_make_folders()
if (length(list.files("data/processed", recursive = TRUE, all.files = TRUE, no.. = TRUE)) ||
    length(list.files("outputs", recursive = TRUE, all.files = TRUE, no.. = TRUE))) {
  stop("Existing analytical objects or outputs found. Run in a fresh extracted copy to avoid stale outputs.", call. = FALSE)
}
# Save the precise execution environment without altering the original analysis.
source("capture_environment.R", encoding = "UTF-8")
nfhs_run_script("R/08_cluster_analysis.R")
nfhs_run_script("R/09_cluster_validation.R")
nfhs_run_script("R/09A_pca2_sensitivity.R")
nfhs_run_script("R/10_cluster_characterization.R")
nfhs_run_script("R/11_cluster_interpretation.R")
source("R/99_build_submission.R", encoding = "UTF-8")
source("check_reference_results.R", encoding = "UTF-8")
message("Pipeline finished. Review reference comparison and generated figures/tables.")
