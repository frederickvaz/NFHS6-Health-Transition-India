# Reporting only. Run AFTER 08, 09, 09A, 10, 11 have completed.
# Sources required scripts in dependency order, never the obsolete 14C exporter.
source("pipeline_helpers.R", encoding = "UTF-8")
source("R/01_setup.R", encoding = "UTF-8")
nfhs_check_root()
nfhs_include_map <- nfhs_map_enabled()
nfhs_require_packages(nfhs_include_map)
nfhs_make_folders()
if (nfhs_include_map) {
  nfhs_check_boundary()
  nfhs_run_script("R/12_mapping.R")
}
for (report_script in c("R/07A_pca_reporting.R",
  "R/13_dictionary_driven_main_tables.R",
  "R/14A_dictionary_driven_supplementary_tables.R",
  "R/14B_dictionary_driven_supplementary_figures.R",
  "R/14E_indicator_selection_documentation.R",
  "R/14F_pca2_sensitivity_outputs.R",
  "R/14H_cluster_validation_reporting.R",
  "R/14G_final_supplementary_word_export.R",
  "R/14D_dictionary_driven_audit.R")) {
  nfhs_run_script(report_script)
}
if (nfhs_include_map) {
  nfhs_run_script("R/15_main_tables_figures_word_export.R")
} else {
  message("Map and combined main Word document skipped; see data/spatial/README.md.")
}
