# Audit only; Script 04 recursively sources 03, 02 and 00_config.
source("pipeline_helpers.R", encoding = "UTF-8")
source("R/01_setup.R", encoding = "UTF-8")
nfhs_check_root()
nfhs_require_packages(FALSE)
nfhs_make_folders()
nfhs_run_script("R/04_data_audit.R")
