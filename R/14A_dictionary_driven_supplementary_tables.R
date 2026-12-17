# R/14A_dictionary_driven_supplementary_tables.R -------------------------
# Final publication edition
# Dictionary-driven Supplementary Tables S1-S5
#
# Requires:
#   data/reference/indicator_dictionary_v2.csv
#   R/00_config.R
#   R/00_indicator_dictionary.R
#
# Produces:
#   Supplementary Tables S1-S5 as CSV files
#   Supplementary table titles and footnotes as a metadata CSV

# -----------------------------------------------------------------------
# 0. Setup
# -----------------------------------------------------------------------

source(here::here("R", "00_config.R"))
source(here::here("R", "00_indicator_dictionary.R"))

required_packages <- c(
  "dplyr",
  "readr",
  "tidyr",
  "here"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0L) {
  stop(
    "Install these packages first: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

source_dir <- here::here(
  "outputs",
  "tables"
)

output_dir <- here::here(
  "outputs",
  "manuscript",
  "supplementary",
  "tables"
)

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

# -----------------------------------------------------------------------
# 1. Helper functions
# -----------------------------------------------------------------------

read_required_csv <- function(filename) {
  path <- file.path(
    source_dir,
    filename
  )

  if (!file.exists(path)) {
    stop(
      "Missing source file:\n",
      path,
      call. = FALSE
    )
  }

  readr::read_csv(
    path,
    show_col_types = FALSE
  )
}

require_columns <- function(
    data,
    required,
    object_name
) {
  missing_columns <- setdiff(
    required,
    names(data)
  )

  if (length(missing_columns) > 0L) {
    stop(
      object_name,
      " is missing required columns: ",
      paste(
        missing_columns,
        collapse = ", "
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}

check_dictionary_matches <- function(
    variables,
    context
) {
  variables <- unique(
    stats::na.omit(
      as.character(
        variables
      )
    )
  )

  unmatched <- setdiff(
    variables,
    indicator_dictionary$variable_name
  )

  if (length(unmatched) > 0L) {
    stop(
      paste0(
        context,
        " contains variables not found in ",
        "indicator_dictionary_v2.csv:\n",
        paste(
          unmatched,
          collapse = ", "
        )
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}

check_duplicate_publication_labels <- function() {
  duplicates <- indicator_dictionary |>
    dplyr::filter(
      !is.na(publication_label),
      publication_label != ""
    ) |>
    dplyr::count(
      publication_label,
      name = "n"
    ) |>
    dplyr::filter(
      n > 1L
    )

  if (nrow(duplicates) > 0L) {
    stop(
      paste0(
        "Duplicate publication labels were found in ",
        "indicator_dictionary_v2.csv:\n",
        paste(
          duplicates$publication_label,
          collapse = "\n"
        )
      ),
      call. = FALSE
    )
  }

  invisible(TRUE)
}

write_supplementary_csv <- function(
    data,
    filename
) {
  path <- file.path(
    output_dir,
    filename
  )

  readr::write_csv(
    data,
    path,
    na = ""
  )

  message(
    "Saved: ",
    path
  )
}

higher_value_text <- function(
    indicator_direction
) {
  dplyr::case_when(
    indicator_direction == "Favourable" ~
      "Better health / greater coverage",
    indicator_direction == "Adverse" ~
      "Worse health / higher risk",
    TRUE ~ as.character(
      indicator_direction
    )
  )
}

check_duplicate_publication_labels()

# -----------------------------------------------------------------------
# 2. Supplementary Table S1
# Complete State/UT cluster membership
# -----------------------------------------------------------------------

s1_source <- read_required_csv(
  "cluster_state_membership.csv"
)

require_columns(
  s1_source,
  c(
    "cluster",
    "State"
  ),
  "cluster_state_membership.csv"
)

cluster_sizes <- s1_source |>
  dplyr::count(
    cluster,
    name = "n_states_uts"
  )

s1 <- s1_source |>
  dplyr::left_join(
    cluster_sizes,
    by = "cluster"
  ) |>
  dplyr::transmute(
    Cluster = as.integer(
      cluster
    ),
    `Cluster name` = unname(
      cluster_name_map[
        as.character(cluster)
      ]
    ),
    `Number of States/UTs` =
      as.integer(
        n_states_uts
      ),
    `State/Union Territory` =
      State
  ) |>
  dplyr::arrange(
    Cluster,
    `State/Union Territory`
  )

if (any(is.na(s1$`Cluster name`))) {
  stop(
    "One or more cluster values in S1 were not found in cluster_name_map.",
    call. = FALSE
  )
}

write_supplementary_csv(
  s1,
  "Supplementary_Table_S1_complete_membership.csv"
)

# -----------------------------------------------------------------------
# 3. Supplementary Table S2
# Complete PCA loading matrix
# -----------------------------------------------------------------------

s2_source <- read_required_csv(
  "pca_loadings_all.csv"
)

require_columns(
  s2_source,
  c(
    "variable",
    "component",
    "loading"
  ),
  "pca_loadings_all.csv"
)

s2_prepared <- s2_source |>
  dplyr::filter(
    component %in% c(
      "PC1",
      "PC2",
      "PC3"
    )
  ) |>
  dplyr::transmute(
    variable_name =
      normalise_variable_key(
        variable
      ),
    Component =
      component,
    Loading =
      as.numeric(
        loading
      )
  )

check_dictionary_matches(
  s2_prepared$variable_name,
  "Supplementary Table S2"
)

s2 <- s2_prepared |>
  tidyr::pivot_wider(
    names_from = Component,
    values_from = Loading
  ) |>
  dplyr::left_join(
    indicator_dictionary |>
      dplyr::select(
        variable_name,
        publication_label,
        domain,
        domain_order,
        indicator_direction,
        direction_order,
        factsheet_number
      ),
    by = "variable_name"
  ) |>
  dplyr::mutate(
    Indicator = dplyr::coalesce(
      publication_label,
      dictionary_label(
        variable_name,
        label_type = "publication"
      )
    ),
    `Higher value indicates` =
      higher_value_text(
        indicator_direction
      ),
    `Dominant principal component` =
      dplyr::case_when(
        abs(PC1) >= abs(PC2) &
          abs(PC1) >= abs(PC3) ~ "PC1",
        abs(PC2) >= abs(PC1) &
          abs(PC2) >= abs(PC3) ~ "PC2",
        TRUE ~ "PC3"
      )
  ) |>
  dplyr::arrange(
    domain_order,
    direction_order,
    factsheet_number
  ) |>
  dplyr::transmute(
    Domain = domain,
    `Higher value indicates`,
    Indicator,
    PC1 = round(
      PC1,
      3
    ),
    PC2 = round(
      PC2,
      3
    ),
    PC3 = round(
      PC3,
      3
    ),
    `Dominant principal component`
  )

write_supplementary_csv(
  s2,
  "Supplementary_Table_S2_complete_PCA_loadings.csv"
)

# -----------------------------------------------------------------------
# 4. Supplementary Table S3
# Standardized cluster centroids in wide format
# -----------------------------------------------------------------------

s3_source <- read_required_csv(
  "cluster_standardized_profiles.csv"
)

require_columns(
  s3_source,
  "cluster",
  "cluster_standardized_profiles.csv"
)

s3_long <- s3_source |>
  tidyr::pivot_longer(
    cols = -dplyr::any_of(
      c(
        "cluster",
        "n_states_uts"
      )
    ),
    names_to = "variable_name",
    values_to =
      "standardized_centroid"
  )

check_dictionary_matches(
  s3_long$variable_name,
  "Supplementary Table S3"
)

s3_long <- s3_long |>
  dplyr::mutate(
    Cluster = as.character(
      cluster
    ),
    `Cluster name` = unname(
      cluster_name_map[
        Cluster
      ]
    )
  )

if (any(is.na(s3_long$`Cluster name`))) {
  stop(
    "One or more cluster values in S3 were not found in cluster_name_map.",
    call. = FALSE
  )
}

s3 <- s3_long |>
  dplyr::left_join(
    indicator_dictionary |>
      dplyr::select(
        variable_name,
        Domain = domain,
        Indicator = publication_label,
        indicator_direction,
        domain_order,
        direction_order,
        factsheet_number
      ),
    by = "variable_name"
  ) |>
  dplyr::mutate(
    Indicator = dplyr::coalesce(
      Indicator,
      dictionary_label(
        variable_name,
        label_type = "publication"
      )
    ),
    `Higher value indicates` =
      higher_value_text(
        indicator_direction
      ),
    standardized_centroid = round(
      as.numeric(
        standardized_centroid
      ),
      3
    ),
    `Cluster display` = paste0(
      "Cluster ",
      Cluster,
      ": ",
      `Cluster name`
    )
  ) |>
  dplyr::select(
    Domain,
    `Higher value indicates`,
    Indicator,
    domain_order,
    direction_order,
    factsheet_number,
    `Cluster display`,
    standardized_centroid
  ) |>
  tidyr::pivot_wider(
    names_from = `Cluster display`,
    values_from =
      standardized_centroid
  ) |>
  dplyr::arrange(
    domain_order,
    direction_order,
    factsheet_number
  ) |>
  dplyr::select(
    -domain_order,
    -direction_order,
    -factsheet_number
  )

write_supplementary_csv(
  s3,
  "Supplementary_Table_S3_standardized_cluster_centroids.csv"
)

# -----------------------------------------------------------------------
# 5. Supplementary Table S4
# Cluster-validation statistics
# -----------------------------------------------------------------------

s4_source <- read_required_csv(
  "cluster_primary_method_metrics.csv"
)

require_columns(
  s4_source,
  c(
    "representation",
    "method",
    "k",
    "average_silhouette",
    "calinski_harabasz",
    "dunn_index",
    "negative_silhouette_percent",
    "minimum_cluster_size",
    "maximum_cluster_size",
    "cluster_size_ratio",
    "composite_rank_score"
  ),
  "cluster_primary_method_metrics.csv"
)

s4 <- s4_source |>
  dplyr::filter(
    representation == "PCA_3PC",
    method == "kmeans"
  ) |>
  dplyr::transmute(
    `Number of clusters (k)` =
      as.integer(
        k
      ),
    `Average silhouette` = round(
      average_silhouette,
      3
    ),
    `Calinski–Harabasz index` = round(
      calinski_harabasz,
      3
    ),
    `Dunn index` = round(
      dunn_index,
      3
    ),
    `Negative silhouette (%)` = round(
      negative_silhouette_percent,
      1
    ),
    `Minimum cluster size` =
      as.integer(
        minimum_cluster_size
      ),
    `Maximum cluster size` =
      as.integer(
        maximum_cluster_size
      ),
    `Cluster-size ratio` = round(
      cluster_size_ratio,
      2
    ),
    `Composite rank score` = round(
      composite_rank_score,
      2
    ),
    `Selected solution` =
      dplyr::if_else(
        k == 3,
        "Yes",
        "No"
      )
  ) |>
  dplyr::arrange(
    `Number of clusters (k)`
  )

if (!identical(
  sort(s4$`Number of clusters (k)`),
  2:6
)) {
  stop(
    "Table S4 must contain all candidate solutions from k = 2 to k = 6.",
    call. = FALSE
  )
}

write_supplementary_csv(
  s4,
  "Supplementary_Table_S4_cluster_validation_statistics.csv"
)

# -----------------------------------------------------------------------
# 6. Supplementary Table S5
# Indicator discrimination statistics
# -----------------------------------------------------------------------

s5_source <- read_required_csv(
  "cluster_indicator_eta_squared.csv"
)

require_columns(
  s5_source,
  c(
    "variable",
    "n_complete",
    "eta_squared",
    "effect_interpretation"
  ),
  "cluster_indicator_eta_squared.csv"
)

s5_source <- s5_source |>
  dplyr::mutate(
    variable_name =
      normalise_variable_key(
        variable
      )
  )

check_dictionary_matches(
  s5_source$variable_name,
  "Supplementary Table S5"
)

s5 <- s5_source |>
  dplyr::left_join(
    indicator_dictionary |>
      dplyr::select(
        variable_name,
        Domain = domain,
        Indicator = publication_label,
        indicator_direction,
        domain_order,
        direction_order,
        factsheet_number
      ),
    by = "variable_name"
  ) |>
  dplyr::mutate(
    Indicator = dplyr::coalesce(
      Indicator,
      dictionary_label(
        variable_name,
        label_type = "publication"
      )
    ),
    `Higher value indicates` =
      higher_value_text(
        indicator_direction
      )
  ) |>
  dplyr::arrange(
    dplyr::desc(
      eta_squared
    ),
    domain_order,
    direction_order,
    factsheet_number
  ) |>
  dplyr::transmute(
    Rank = dplyr::row_number(),
    Domain,
    Indicator,
    `Higher value indicates`,
    `Complete State/UT observations` =
      as.integer(
        n_complete
      ),
    `η²` = round(
      eta_squared,
      3
    ),
    `Effect-size interpretation` =
      effect_interpretation
  )

write_supplementary_csv(
  s5,
  "Supplementary_Table_S5_indicator_discrimination.csv"
)

# -----------------------------------------------------------------------
# 7. Titles and footnotes for Word export
# -----------------------------------------------------------------------

supplementary_table_metadata <- tibble::tribble(
  ~table_id, ~title, ~footnote,
  "S1",
  "Complete State/UT cluster membership",
  paste0(
    "States and Union Territories are grouped according to the selected ",
    "PCA-based k-means solution with k = 3."
  ),
  "S2",
  "Complete PCA loading matrix",
  paste0(
    "PCA = principal component analysis. Loadings are shown for the first ",
    "three principal components. The dominant principal component is the ",
    "component with the largest absolute loading for that indicator."
  ),
  "S3",
  "Standardized cluster centroids",
  paste0(
    "Centroids are expressed as z-scores. Positive values indicate cluster ",
    "means above the overall mean, and negative values indicate cluster ",
    "means below the overall mean."
  ),
  "S4",
  "Cluster-validation statistics",
  paste0(
    "Validation statistics are shown for PCA-based k-means clustering. ",
    "The selected solution was k = 3."
  ),
  "S5",
  "Indicator discrimination statistics",
  paste0(
    "η² denotes the proportion of between-State/UT variation explained by ",
    "cluster membership. Indicators are ranked in descending order of η²."
  )
)

write_supplementary_csv(
  supplementary_table_metadata,
  "Supplementary_Table_metadata.csv"
)

# -----------------------------------------------------------------------
# 8. Completion message
# -----------------------------------------------------------------------

message(
  "\nScript 14A completed successfully.\n",
  "Supplementary Tables S1-S5 and metadata written to:\n",
  output_dir,
  "\n"
)
