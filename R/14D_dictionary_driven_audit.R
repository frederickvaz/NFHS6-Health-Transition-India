# R/14D_dictionary_driven_audit.R ----------------------------------------
# Submission-output audit for the dictionary-driven workflow.

source(here::here("R", "00_config.R"))
source(here::here("R", "00_indicator_dictionary.R"))

required_packages <- c(
  "dplyr", "readr", "stringr", "purrr", "here"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0L) {
  stop(
    "Install these packages first: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

audit_dir <- here::here(
  "outputs",
  "manuscript"
)

dir.create(
  audit_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

expected_outputs <- tibble::tribble(
  ~category, ~output_name, ~relative_path,
  "Main table", "Table 1 CSV",
  "outputs/manuscript/tables/Table_1_PCA_summary_dictionary_v3.csv",
  "Main table", "Table 2 CSV",
  "outputs/manuscript/tables/Table_2_cluster_characteristics_dictionary_v3.csv",
  "Main table", "Main manuscript Word document",
  "outputs/manuscript/tables/Manuscript_tables_dictionary_v3.docx",
  "Supplementary table", "Table S1",
  "outputs/manuscript/supplementary/tables/Supplementary_Table_S1_complete_membership.csv",
  "Supplementary table", "Table S2",
  "outputs/manuscript/supplementary/tables/Supplementary_Table_S2_complete_PCA_loadings.csv",
  "Supplementary table", "Table S3",
  "outputs/manuscript/supplementary/tables/Supplementary_Table_S3_standardized_cluster_centroids.csv",
  "Supplementary table", "Table S4",
  "outputs/manuscript/supplementary/tables/Supplementary_Table_S4_cluster_validation_statistics.csv",
  "Supplementary table", "Table S5",
  "outputs/manuscript/supplementary/tables/Supplementary_Table_S5_indicator_discrimination.csv",
  "Supplementary document", "Supplementary Word document",
  "outputs/manuscript/supplementary/Supplementary_appendix_final.docx",
  "Supplementary figure", "Figure S1 PNG",
  "outputs/manuscript/supplementary/figures/Supplementary_Figure_S1_scree_plot.png",
  "Supplementary figure", "Figure S2 PNG",
  "outputs/manuscript/supplementary/figures/Supplementary_Figure_S2_cluster_profile_heatmap.png",
  "Supplementary figure", "Figure S3 PNG",
  "outputs/manuscript/supplementary/figures/Supplementary_Figure_S3_indicator_correlation_matrix.png",
  "Supplementary figure", "Figure S4 PNG",
  "outputs/manuscript/supplementary/figures/Supplementary_Figure_S4_cluster_validation.png",
  "Supplementary table", "Table S6",
  "outputs/indicator_documentation/Table_S6_indicator_selection.csv",
  "Supplementary table", "Table S7A",
  "outputs/pca2_publication/Table_S7A_pca2_comparison.csv",
  "Supplementary table", "Table S7B",
  "outputs/pca2_publication/Table_S7B_membership_changes.csv",
  "Supplementary table", "Table S8A",
  "outputs/manuscript/supplementary/tables/Supplementary_Table_S8A_bootstrap_stability.csv",
  "Supplementary table", "Table S8B",
  "outputs/manuscript/supplementary/tables/Supplementary_Table_S8B_sensitivity_agreement.csv",
  "Supplementary table", "Table S8C",
  "outputs/manuscript/supplementary/tables/Supplementary_Table_S8C_validation_framework.csv",
  "Supplementary figure", "Figure S1B",
  "outputs/pca_reporting/pca_parallel_analysis_clarified.png",
  "Supplementary figure", "Figure S5",
  "outputs/pca2_publication/Figure_S5_pca2_alluvial.png",
  "Main figure", "Figure 1",
  "outputs/figures/pca_cluster_map_pc1_pc3.png"
) |>
  dplyr::mutate(
    full_path = here::here(relative_path),
    exists = file.exists(full_path),
    size_bytes = dplyr::if_else(
      exists,
      as.numeric(file.info(full_path)$size),
      NA_real_
    ),
    modified = dplyr::if_else(
      exists,
      as.character(file.info(full_path)$mtime),
      NA_character_
    ),
    status = dplyr::if_else(
      exists & size_bytes > 0,
      "PASS",
      "FAIL"
    )
  )

dictionary_checks <- tibble::tribble(
  ~check, ~passed, ~details,
  "Required dictionary columns present",
  all(
    c(
      "variable_name",
      "factsheet_number",
      "official_nfhs6_indicator",
      "publication_label",
      "figure_label",
      "domain",
      "unit",
      "higher_value_indicates"
    ) %in% names(indicator_dictionary)
  ),
  paste(
    "Columns:",
    paste(
      names(indicator_dictionary),
      collapse = ", "
    )
  ),
  "No duplicate variable names",
  !anyDuplicated(
    indicator_dictionary$variable_name
  ),
  paste(
    "Duplicate count:",
    sum(
      duplicated(
        indicator_dictionary$variable_name
      )
    )
  ),
  "No duplicate publication labels",
  !anyDuplicated(
    indicator_dictionary$publication_label
  ),
  paste(
    "Duplicate count:",
    sum(
      duplicated(
        indicator_dictionary$publication_label
      )
    )
  ),
  "No missing publication labels",
  !any(
    is.na(
      indicator_dictionary$publication_label
    ) |
      indicator_dictionary$publication_label == ""
  ),
  paste(
    "Missing count:",
    sum(
      is.na(
        indicator_dictionary$publication_label
      ) |
        indicator_dictionary$publication_label == ""
    )
  ),
  "No missing higher-value interpretation",
  !any(
    is.na(
      indicator_dictionary$higher_value_indicates
    ) |
      indicator_dictionary$higher_value_indicates == ""
  ),
  paste(
    "Missing count:",
    sum(
      is.na(
        indicator_dictionary$higher_value_indicates
      ) |
        indicator_dictionary$higher_value_indicates == ""
    )
  )
) |>
  dplyr::mutate(
    status = dplyr::if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

csv_paths <- expected_outputs |>
  dplyr::filter(
    stringr::str_detect(
      relative_path,
      "\\.csv$"
    ),
    exists
  ) |>
  dplyr::pull(full_path)

abbreviation_patterns <- c(
  "\\bWomen bmi low\\b",
  "\\bMen bmi low\\b",
  "\\bWomen overweight\\b",
  "\\bMen overweight\\b",
  "\\bWomen hypertension\\b",
  "\\bMen hypertension\\b",
  "\\bWomen diabetes\\b",
  "\\bMen diabetes\\b",
  "\\bTfr\\b",
  "\\bAnc4\\b",
  "\\bCsection\\b",
  "\\bInstitutional delivery\\b",
  "\\bMobile phone women\\b",
  "\\bWomen tobacco\\b",
  "\\bMen tobacco\\b",
  "\\bWomen alcohol\\b",
  "\\bMen alcohol\\b",
  "\\bUnderweight under 5\\b",
  "\\bStunting under 5\\b",
  "\\bOverweight under 5\\b"
)

abbreviation_audit <- purrr::map_dfr(
  csv_paths,
  function(path) {
    text <- paste(
      readLines(
        path,
        warn = FALSE,
        encoding = "UTF-8"
      ),
      collapse = "\n"
    )

    hits <- abbreviation_patterns[
      stringr::str_detect(
        text,
        abbreviation_patterns
      )
    ]

    tibble::tibble(
      file = basename(path),
      abbreviated_labels_found =
        paste(hits, collapse = "; "),
      passed = length(hits) == 0L,
      status = ifelse(
        length(hits) == 0L,
        "PASS",
        "FAIL"
      )
    )
  }
)

row_count_checks <- tibble::tibble(
  table = c(
    "S1",
    "S2",
    "S3",
    "S4",
    "S5"
  ),
  path = c(
    "outputs/manuscript/supplementary/tables/Supplementary_Table_S1_complete_membership.csv",
    "outputs/manuscript/supplementary/tables/Supplementary_Table_S2_complete_PCA_loadings.csv",
    "outputs/manuscript/supplementary/tables/Supplementary_Table_S3_standardized_cluster_centroids.csv",
    "outputs/manuscript/supplementary/tables/Supplementary_Table_S4_cluster_validation_statistics.csv",
    "outputs/manuscript/supplementary/tables/Supplementary_Table_S5_indicator_discrimination.csv"
  )
) |>
  dplyr::mutate(
    full_path = here::here(path),
    exists = file.exists(full_path),
    row_count = purrr::map_int(
      full_path,
      function(x) {
        if (!file.exists(x)) {
          return(NA_integer_)
        }

        nrow(
          readr::read_csv(
            x,
            show_col_types = FALSE
          )
        )
      }
    ),
    expected_rows = c(
      35L,
      30L,
      30L,
      5L,
      30L
    ),
    passed = exists &
      row_count == expected_rows,
    status = dplyr::if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

readr::write_csv(
  expected_outputs |>
    dplyr::select(
      category,
      output_name,
      relative_path,
      exists,
      size_bytes,
      modified,
      status
    ),
  file.path(
    audit_dir,
    "submission_output_audit_v3.csv"
  )
)

readr::write_csv(
  dictionary_checks,
  file.path(
    audit_dir,
    "dictionary_quality_audit_v3.csv"
  )
)

readr::write_csv(
  abbreviation_audit,
  file.path(
    audit_dir,
    "abbreviation_audit_v3.csv"
  )
)

readr::write_csv(
  row_count_checks |>
    dplyr::select(
      table,
      path,
      exists,
      row_count,
      expected_rows,
      passed,
      status
    ),
  file.path(
    audit_dir,
    "supplementary_row_count_audit_v3.csv"
  )
)

overall_pass <- all(
  expected_outputs$status == "PASS"
) &&
  all(
    dictionary_checks$status == "PASS"
  ) &&
  all(
    abbreviation_audit$status == "PASS"
  ) &&
  all(
    row_count_checks$status == "PASS"
  )

summary_path <- file.path(
  audit_dir,
  "submission_audit_summary_v3.txt"
)

writeLines(
  c(
    "NFHS-6 Submission Audit Version 3",
    "================================",
    paste(
      "Overall status:",
      ifelse(overall_pass, "PASS", "REVIEW REQUIRED")
    ),
    "",
    paste(
      "Missing or empty expected outputs:",
      sum(expected_outputs$status != "PASS")
    ),
    paste(
      "Dictionary checks failed:",
      sum(dictionary_checks$status != "PASS")
    ),
    paste(
      "Files containing abbreviated labels:",
      sum(abbreviation_audit$status != "PASS")
    ),
    paste(
      "Supplementary row-count checks failed:",
      sum(row_count_checks$status != "PASS")
    )
  ),
  con = summary_path
)

message(
  "\nScript 14D completed.\nOverall audit status: ",
  ifelse(
    overall_pass,
    "PASS",
    "REVIEW REQUIRED"
  ),
  "\nAudit files written to:\n",
  audit_dir
)
