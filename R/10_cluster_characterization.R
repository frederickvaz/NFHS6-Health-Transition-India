# R/10_cluster_characterization.R ----------------------------------------
# Characterize the confirmed NFHS-6 cluster solution using original-scale
# and standardized indicators.
#
# Outputs:
#   - Cluster sizes
#   - State/UT cluster membership
#   - Region distribution by cluster
#   - Original-scale cluster means, medians, and standard deviations
#   - Standardized cluster profiles
#   - Indicator discriminatory strength using eta-squared
#   - Top distinguishing indicators for each cluster
#   - Cluster-profile heatmap
#   - Saved characterization RDS object
#
# IMPORTANT:
# Eta-squared is used descriptively. Because the clusters were constructed
# using the same indicators, inferential ANOVA p-values are not reported.

# -----------------------------------------------------------------------
# 1. Project configuration and packages
# -----------------------------------------------------------------------

source(here::here("R", "00_config.R"))

required_packages <- c(
  "dplyr",
  "tidyr",
  "purrr",
  "tibble",
  "readr",
  "ggplot2",
  "forcats",
  "scales",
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
    "The following required packages are not installed: ",
    paste(missing_packages, collapse = ", "),
    "\nInstall them before running Script 10.",
    call. = FALSE
  )
}

# -----------------------------------------------------------------------
# 2. File paths and output directories
# -----------------------------------------------------------------------

processed_dir <- here::here("data", "processed")
table_dir <- here::here("outputs", "tables")
figure_dir <- here::here("outputs", "figures")

dir.create(
  table_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  figure_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

nfhs_clean_path <- file.path(
  processed_dir,
  "nfhs_clean.rds"
)

cluster_analysis_path <- file.path(
  processed_dir,
  "cluster_analysis.rds"
)

variable_assessment_path <- file.path(
  processed_dir,
  "variable_assessment.rds"
)

dimension_reduction_path <- file.path(
  processed_dir,
  "dimension_reduction.rds"
)

required_files <- c(
  nfhs_clean_path,
  cluster_analysis_path
)

missing_files <- required_files[
  !file.exists(required_files)
]

if (length(missing_files) > 0L) {
  stop(
    "Required file(s) not found:\n",
    paste(missing_files, collapse = "\n"),
    call. = FALSE
  )
}

# -----------------------------------------------------------------------
# 3. Load processed analysis objects
# -----------------------------------------------------------------------

nfhs_clean <- readRDS(nfhs_clean_path)
cluster_analysis <- readRDS(cluster_analysis_path)

variable_assessment <- if (file.exists(variable_assessment_path)) {
  readRDS(variable_assessment_path)
} else {
  NULL
}

dimension_reduction <- if (file.exists(dimension_reduction_path)) {
  readRDS(dimension_reduction_path)
} else {
  NULL
}

if (!is.data.frame(nfhs_clean)) {
  stop(
    "`nfhs_clean.rds` does not contain a data frame.",
    call. = FALSE
  )
}

if (!"State" %in% names(nfhs_clean)) {
  stop(
    "`nfhs_clean` does not contain a `State` column.",
    call. = FALSE
  )
}

# -----------------------------------------------------------------------
# 4. Identify the confirmed primary clustering solution
# -----------------------------------------------------------------------
# Prefer a formally confirmed final solution where available.
# Otherwise use the predefined primary solution.

valid_single_string <- function(x) {
  !is.null(x) &&
    length(x) == 1L &&
    !is.na(x) &&
    nzchar(as.character(x))
}

if (valid_single_string(cluster_analysis$final_solution_id)) {

  primary_solution_id <- as.character(
    cluster_analysis$final_solution_id
  )

  solution_source <- "final_solution_id"

} else if (
  valid_single_string(
    cluster_analysis$predefined_primary_solution_id
  )
) {

  primary_solution_id <- as.character(
    cluster_analysis$predefined_primary_solution_id
  )

  solution_source <- "predefined_primary_solution_id"

} else {

  stop(
    "No valid `final_solution_id` or ",
    "`predefined_primary_solution_id` was found in ",
    "`cluster_analysis.rds`.",
    call. = FALSE
  )
}

message(
  "Characterizing solution: ",
  primary_solution_id,
  " [source: ",
  solution_source,
  "]"
)

# -----------------------------------------------------------------------
# 5. Extract State/UT membership
# -----------------------------------------------------------------------

assignments_object <- cluster_analysis$all_cluster_assignments

if (is.null(assignments_object)) {
  stop(
    "`cluster_analysis.rds` does not contain ",
    "`all_cluster_assignments`.",
    call. = FALSE
  )
}

if (!is.data.frame(assignments_object)) {
  stop(
    "`all_cluster_assignments` is not a data frame.",
    call. = FALSE
  )
}

required_assignment_columns <- c(
  "State",
  "Region",
  "representation",
  "method",
  "k",
  "cluster",
  "solution_id"
)

missing_assignment_columns <- setdiff(
  required_assignment_columns,
  names(assignments_object)
)

if (length(missing_assignment_columns) > 0L) {
  stop(
    "`all_cluster_assignments` is missing required columns: ",
    paste(
      missing_assignment_columns,
      collapse = ", "
    ),
    call. = FALSE
  )
}

cluster_membership <- assignments_object |>
  dplyr::filter(
    solution_id == primary_solution_id
  ) |>
  dplyr::select(
    State,
    Region,
    representation,
    method,
    k,
    cluster,
    solution_id
  ) |>
  dplyr::distinct() |>
  dplyr::mutate(
    State = as.character(State),
    Region = as.character(Region),
    representation = as.character(representation),
    method = as.character(method),
    solution_id = as.character(solution_id),
    cluster = factor(
      cluster,
      levels = sort(unique(cluster))
    )
  ) |>
  dplyr::arrange(
    cluster,
    State
  )

if (nrow(cluster_membership) == 0L) {

  available_solution_ids <- assignments_object |>
    dplyr::distinct(solution_id) |>
    dplyr::arrange(solution_id) |>
    dplyr::pull(solution_id)

  stop(
    "No cluster assignments were found for `",
    primary_solution_id,
    "`.\nAvailable solution IDs:\n",
    paste(
      available_solution_ids,
      collapse = "\n"
    ),
    call. = FALSE
  )
}

if (anyDuplicated(cluster_membership$State) > 0L) {

  duplicated_states <- cluster_membership |>
    dplyr::filter(
      duplicated(State) |
        duplicated(State, fromLast = TRUE)
    ) |>
    dplyr::distinct(State) |>
    dplyr::pull(State)

  stop(
    "Duplicate State/UT assignments were found for: ",
    paste(
      duplicated_states,
      collapse = ", "
    ),
    call. = FALSE
  )
}

expected_n <- cluster_analysis$number_of_units

if (
  !is.null(expected_n) &&
  length(expected_n) == 1L &&
  !is.na(expected_n) &&
  nrow(cluster_membership) != expected_n
) {
  warning(
    "The extracted solution contains ",
    nrow(cluster_membership),
    " units, whereas `cluster_analysis$number_of_units` reports ",
    expected_n,
    ".",
    call. = FALSE
  )
}

if (nrow(cluster_membership) != 35L) {
  warning(
    "Expected 35 States/UTs after excluding Manipur, but found ",
    nrow(cluster_membership),
    ".",
    call. = FALSE
  )
}

number_of_clusters <- dplyr::n_distinct(
  cluster_membership$cluster
)

if (number_of_clusters != 3L) {
  warning(
    "Expected 3 clusters, but found ",
    number_of_clusters,
    ".",
    call. = FALSE
  )
}

cluster_count_vector <- table(
  cluster_membership$cluster
)

message(
  "Loaded ",
  nrow(cluster_membership),
  " State/UT assignments across ",
  number_of_clusters,
  " clusters: ",
  paste(
    paste0(
      "Cluster ",
      names(cluster_count_vector),
      "=",
      as.integer(cluster_count_vector)
    ),
    collapse = ", "
  )
)

# -----------------------------------------------------------------------
# 6. Identify retained indicator variables
# -----------------------------------------------------------------------
# The script searches saved analysis objects first and then falls back to
# `indicator_vars` defined in 00_config.R.

extract_first_character_vector <- function(
    object,
    candidate_names
) {

  if (is.null(object) || !is.list(object)) {
    return(NULL)
  }

  for (candidate in candidate_names) {

    value <- object[[candidate]]

    if (
      !is.null(value) &&
      is.atomic(value) &&
      length(value) > 0L
    ) {
      return(
        unique(as.character(value))
      )
    }
  }

  NULL
}

candidate_variable_fields <- c(
  "retained_variables",
  "retained_vars",
  "selected_variables",
  "selected_vars",
  "final_variables",
  "final_indicator_vars",
  "indicator_vars",
  "pca_variables",
  "variables_used",
  "analysis_variables"
)

characterization_vars <- extract_first_character_vector(
  dimension_reduction,
  candidate_variable_fields
)

variable_source <- NULL

if (!is.null(characterization_vars)) {

  variable_source <- "dimension_reduction.rds"

} else {

  characterization_vars <- extract_first_character_vector(
    variable_assessment,
    candidate_variable_fields
  )

  if (!is.null(characterization_vars)) {
    variable_source <- "variable_assessment.rds"
  }
}

if (
  is.null(characterization_vars) &&
  exists(
    "retained_vars",
    inherits = TRUE
  )
) {

  characterization_vars <- unique(
    as.character(
      get(
        "retained_vars",
        inherits = TRUE
      )
    )
  )

  variable_source <- "retained_vars from project configuration"
}

if (
  is.null(characterization_vars) &&
  exists(
    "indicator_vars",
    inherits = TRUE
  )
) {

  characterization_vars <- unique(
    as.character(
      get(
        "indicator_vars",
        inherits = TRUE
      )
    )
  )

  variable_source <- "indicator_vars from project configuration"
}

if (is.null(characterization_vars)) {
  stop(
    "The retained indicator list could not be identified. ",
    "Inspect `names(dimension_reduction)` and ",
    "`names(variable_assessment)` to identify the stored variable list.",
    call. = FALSE
  )
}

characterization_vars <- unique(
  characterization_vars[
    !is.na(characterization_vars) &
      nzchar(characterization_vars)
  ]
)

available_characterization_vars <- intersect(
  characterization_vars,
  names(nfhs_clean)
)

missing_characterization_vars <- setdiff(
  characterization_vars,
  names(nfhs_clean)
)

if (length(missing_characterization_vars) > 0L) {
  warning(
    "The following retained variables were not found in `nfhs_clean` ",
    "and will be excluded:\n",
    paste(
      missing_characterization_vars,
      collapse = ", "
    ),
    call. = FALSE
  )
}

characterization_vars <- available_characterization_vars

if (length(characterization_vars) == 0L) {
  stop(
    "None of the retained indicators were found in `nfhs_clean`.",
    call. = FALSE
  )
}

non_numeric_vars <- characterization_vars[
  !vapply(
    nfhs_clean[characterization_vars],
    is.numeric,
    logical(1)
  )
]

if (length(non_numeric_vars) > 0L) {
  stop(
    "The following characterization indicators are not numeric: ",
    paste(
      non_numeric_vars,
      collapse = ", "
    ),
    call. = FALSE
  )
}

message(
  "Using ",
  length(characterization_vars),
  " indicators from ",
  variable_source,
  "."
)

# -----------------------------------------------------------------------
# 7. Construct the characterization dataset
# -----------------------------------------------------------------------
# Region from cluster membership is retained. Region from nfhs_clean is
# removed before the join to prevent Region.x and Region.y.

profile_data <- nfhs_clean |>
  dplyr::select(
    -dplyr::any_of(
      c(
        "Region",
        "cluster",
        "representation",
        "method",
        "k",
        "solution_id"
      )
    )
  ) |>
  dplyr::inner_join(
    cluster_membership,
    by = "State"
  ) |>
  dplyr::select(
    State,
    Region,
    representation,
    method,
    k,
    solution_id,
    cluster,
    dplyr::all_of(characterization_vars)
  ) |>
  dplyr::arrange(
    cluster,
    State
  )

missing_membership_states <- setdiff(
  cluster_membership$State,
  profile_data$State
)

if (length(missing_membership_states) > 0L) {
  stop(
    "The following clustered States/UTs were not found in `nfhs_clean`: ",
    paste(
      missing_membership_states,
      collapse = ", "
    ),
    call. = FALSE
  )
}

if (nrow(profile_data) != nrow(cluster_membership)) {
  stop(
    "The characterization dataset contains ",
    nrow(profile_data),
    " rows, but the membership table contains ",
    nrow(cluster_membership),
    " rows.",
    call. = FALSE
  )
}

# -----------------------------------------------------------------------
# 8. Document and impute isolated missing values
# -----------------------------------------------------------------------
# Indicator-wise median imputation is applied to ensure that the profile
# data correspond to the missing-data strategy used before PCA.
#
# Manipur has already been excluded and should not appear here.

missing_before_imputation <- purrr::map_dfr(
  characterization_vars,
  function(v) {

    missing_rows <- which(
      is.na(profile_data[[v]])
    )

    if (length(missing_rows) == 0L) {
      return(
        tibble::tibble(
          State = character(),
          variable = character(),
          imputation_value = numeric()
        )
      )
    }

    indicator_median <- stats::median(
      profile_data[[v]],
      na.rm = TRUE
    )

    tibble::tibble(
      State = profile_data$State[missing_rows],
      variable = v,
      imputation_value = indicator_median
    )
  }
)

if (nrow(missing_before_imputation) > 0L) {

  readr::write_csv(
    missing_before_imputation,
    file.path(
      table_dir,
      "cluster_characterization_imputation_log.csv"
    )
  )

  message(
    "Applying indicator-wise median imputation to ",
    nrow(missing_before_imputation),
    " isolated missing value(s)."
  )

} else {

  readr::write_csv(
    tibble::tibble(
      State = character(),
      variable = character(),
      imputation_value = numeric()
    ),
    file.path(
      table_dir,
      "cluster_characterization_imputation_log.csv"
    )
  )

  message(
    "No missing indicator values required imputation."
  )
}

profile_data <- profile_data |>
  dplyr::mutate(
    dplyr::across(
      dplyr::all_of(characterization_vars),
      ~ {
        replacement_value <- stats::median(
          .x,
          na.rm = TRUE
        )

        dplyr::if_else(
          is.na(.x),
          replacement_value,
          .x
        )
      }
    )
  )

remaining_missing <- profile_data |>
  dplyr::summarise(
    dplyr::across(
      dplyr::all_of(characterization_vars),
      ~ sum(is.na(.x))
    )
  ) |>
  tidyr::pivot_longer(
    cols = dplyr::everything(),
    names_to = "variable",
    values_to = "missing_n"
  ) |>
  dplyr::filter(
    missing_n > 0L
  )

if (nrow(remaining_missing) > 0L) {
  stop(
    "Missing values remain after median imputation. ",
    "Review indicators with entirely missing or invalid data.",
    call. = FALSE
  )
}

# -----------------------------------------------------------------------
# 9. Cluster sizes and State/UT membership
# -----------------------------------------------------------------------

cluster_sizes <- cluster_membership |>
  dplyr::count(
    cluster,
    name = "n_states_uts"
  ) |>
  dplyr::mutate(
    percentage = round(
      100 * n_states_uts / sum(n_states_uts),
      1
    )
  ) |>
  dplyr::arrange(
    cluster
  )

cluster_state_membership <- cluster_membership |>
  dplyr::select(
    cluster,
    State,
    Region,
    representation,
    method,
    k,
    solution_id
  ) |>
  dplyr::arrange(
    cluster,
    State
  )

region_distribution <- cluster_membership |>
  dplyr::count(
    cluster,
    Region,
    name = "n_states_uts"
  ) |>
  dplyr::group_by(
    cluster
  ) |>
  dplyr::mutate(
    within_cluster_percentage = round(
      100 * n_states_uts / sum(n_states_uts),
      1
    )
  ) |>
  dplyr::ungroup() |>
  dplyr::arrange(
    cluster,
    dplyr::desc(n_states_uts),
    Region
  )

readr::write_csv(
  cluster_sizes,
  file.path(
    table_dir,
    "cluster_sizes.csv"
  )
)

readr::write_csv(
  cluster_state_membership,
  file.path(
    table_dir,
    "cluster_state_membership.csv"
  )
)

readr::write_csv(
  region_distribution,
  file.path(
    table_dir,
    "cluster_region_distribution.csv"
  )
)

# -----------------------------------------------------------------------
# 10. Original-scale cluster profiles
# -----------------------------------------------------------------------

cluster_raw_means <- profile_data |>
  dplyr::group_by(
    cluster
  ) |>
  dplyr::summarise(
    n_states_uts = dplyr::n(),
    dplyr::across(
      dplyr::all_of(characterization_vars),
      ~ mean(.x)
    ),
    .groups = "drop"
  )

cluster_raw_medians <- profile_data |>
  dplyr::group_by(
    cluster
  ) |>
  dplyr::summarise(
    n_states_uts = dplyr::n(),
    dplyr::across(
      dplyr::all_of(characterization_vars),
      ~ stats::median(.x)
    ),
    .groups = "drop"
  )

cluster_raw_standard_deviations <- profile_data |>
  dplyr::group_by(
    cluster
  ) |>
  dplyr::summarise(
    n_states_uts = dplyr::n(),
    dplyr::across(
      dplyr::all_of(characterization_vars),
      ~ stats::sd(.x)
    ),
    .groups = "drop"
  )

readr::write_csv(
  cluster_raw_means,
  file.path(
    table_dir,
    "cluster_raw_means.csv"
  )
)

readr::write_csv(
  cluster_raw_medians,
  file.path(
    table_dir,
    "cluster_raw_medians.csv"
  )
)

readr::write_csv(
  cluster_raw_standard_deviations,
  file.path(
    table_dir,
    "cluster_raw_standard_deviations.csv"
  )
)

# -----------------------------------------------------------------------
# 11. Standardize indicators across all 35 States/UTs
# -----------------------------------------------------------------------

standardization_parameters <- purrr::map_dfr(
  characterization_vars,
  function(v) {

    indicator_values <- profile_data[[v]]

    tibble::tibble(
      variable = v,
      overall_mean = mean(indicator_values),
      overall_sd = stats::sd(indicator_values)
    )
  }
)

zero_variance_vars <- standardization_parameters |>
  dplyr::filter(
    is.na(overall_sd) |
      overall_sd == 0
  ) |>
  dplyr::pull(
    variable
  )

if (length(zero_variance_vars) > 0L) {

  warning(
    "The following zero-variance indicators were excluded from ",
    "standardized profiling: ",
    paste(
      zero_variance_vars,
      collapse = ", "
    ),
    call. = FALSE
  )

  characterization_vars <- setdiff(
    characterization_vars,
    zero_variance_vars
  )
}

if (length(characterization_vars) == 0L) {
  stop(
    "No nonconstant indicators remain for characterization.",
    call. = FALSE
  )
}

z_data <- profile_data |>
  dplyr::mutate(
    dplyr::across(
      dplyr::all_of(characterization_vars),
      ~ {
        indicator_mean <- mean(.x)
        indicator_sd <- stats::sd(.x)

        (.x - indicator_mean) / indicator_sd
      }
    )
  )

cluster_z_means <- z_data |>
  dplyr::group_by(
    cluster
  ) |>
  dplyr::summarise(
    n_states_uts = dplyr::n(),
    dplyr::across(
      dplyr::all_of(characterization_vars),
      ~ mean(.x)
    ),
    .groups = "drop"
  )

readr::write_csv(
  standardization_parameters,
  file.path(
    table_dir,
    "indicator_standardization_parameters.csv"
  )
)

readr::write_csv(
  cluster_z_means,
  file.path(
    table_dir,
    "cluster_standardized_profiles.csv"
  )
)

# -----------------------------------------------------------------------
# 12. Indicator discrimination using eta-squared
# -----------------------------------------------------------------------
# Eta-squared:
#
#       between-cluster sum of squares
# η² = --------------------------------
#             total sum of squares
#
# This is a descriptive measure of how strongly an indicator separates
# the empirically derived clusters.

eta_squared <- purrr::map_dfr(
  characterization_vars,
  function(v) {

    analysis_data <- profile_data |>
      dplyr::select(
        cluster,
        value = dplyr::all_of(v)
      ) |>
      dplyr::filter(
        !is.na(cluster),
        !is.na(value)
      )

    if (
      nrow(analysis_data) == 0L ||
      dplyr::n_distinct(analysis_data$value) < 2L ||
      dplyr::n_distinct(analysis_data$cluster) < 2L
    ) {
      return(
        tibble::tibble(
          variable = v,
          n_complete = nrow(analysis_data),
          eta_squared = NA_real_
        )
      )
    }

    overall_mean <- mean(
      analysis_data$value
    )

    cluster_summary <- analysis_data |>
      dplyr::group_by(
        cluster
      ) |>
      dplyr::summarise(
        n = dplyr::n(),
        cluster_mean = mean(value),
        .groups = "drop"
      )

    ss_between <- sum(
      cluster_summary$n *
        (
          cluster_summary$cluster_mean -
            overall_mean
        )^2
    )

    ss_total <- sum(
      (
        analysis_data$value -
          overall_mean
      )^2
    )

    eta_value <- if (ss_total > 0) {
      ss_between / ss_total
    } else {
      NA_real_
    }

    tibble::tibble(
      variable = v,
      n_complete = nrow(analysis_data),
      eta_squared = eta_value
    )
  }
) |>
  dplyr::mutate(
    eta_squared_rank = dplyr::min_rank(
      dplyr::desc(eta_squared)
    ),
    effect_interpretation = dplyr::case_when(
      is.na(eta_squared) ~ NA_character_,
      eta_squared >= 0.14 ~ "Large",
      eta_squared >= 0.06 ~ "Moderate",
      eta_squared >= 0.01 ~ "Small",
      TRUE ~ "Very small"
    )
  ) |>
  dplyr::arrange(
    dplyr::desc(eta_squared),
    variable
  )

readr::write_csv(
  eta_squared,
  file.path(
    table_dir,
    "cluster_indicator_eta_squared.csv"
  )
)

# -----------------------------------------------------------------------
# 13. Long-format cluster profiles
# -----------------------------------------------------------------------

cluster_profile_long <- cluster_z_means |>
  dplyr::select(
    -n_states_uts
  ) |>
  tidyr::pivot_longer(
    cols = -cluster,
    names_to = "variable",
    values_to = "z_mean"
  ) |>
  dplyr::left_join(
    eta_squared |>
      dplyr::select(
        variable,
        eta_squared,
        eta_squared_rank,
        effect_interpretation
      ),
    by = "variable"
  ) |>
  dplyr::arrange(
    eta_squared_rank,
    cluster
  )

readr::write_csv(
  cluster_profile_long,
  file.path(
    table_dir,
    "cluster_profiles_long.csv"
  )
)

# -----------------------------------------------------------------------
# 14. Top distinguishing indicators for each cluster
# -----------------------------------------------------------------------
# Indicators are ranked by the absolute magnitude of their cluster mean
# z-score. The sign indicates whether the cluster lies above or below the
# overall State/UT mean.
#
# Positive does not automatically mean favourable. Indicator direction
# must be considered during substantive interpretation.

top_indicators_by_cluster <- cluster_profile_long |>
  dplyr::group_by(
    cluster
  ) |>
  dplyr::arrange(
    dplyr::desc(abs(z_mean)),
    .by_group = TRUE
  ) |>
  dplyr::slice_head(
    n = 10L
  ) |>
  dplyr::mutate(
    profile_direction = dplyr::case_when(
      z_mean > 0 ~ "Above overall mean",
      z_mean < 0 ~ "Below overall mean",
      TRUE ~ "At overall mean"
    ),
    absolute_z_mean = abs(z_mean)
  ) |>
  dplyr::ungroup() |>
  dplyr::select(
    cluster,
    variable,
    z_mean,
    absolute_z_mean,
    profile_direction,
    eta_squared,
    eta_squared_rank,
    effect_interpretation
  )

readr::write_csv(
  top_indicators_by_cluster,
  file.path(
    table_dir,
    "cluster_top_distinguishing_indicators.csv"
  )
)

# -----------------------------------------------------------------------
# 15. Indicators with the greatest overall cluster separation
# -----------------------------------------------------------------------

top_separating_indicators <- eta_squared |>
  dplyr::filter(
    !is.na(eta_squared)
  ) |>
  dplyr::slice_head(
    n = 15L
  )

readr::write_csv(
  top_separating_indicators,
  file.path(
    table_dir,
    "cluster_top_separating_indicators.csv"
  )
)

# -----------------------------------------------------------------------
# 16. Full standardized-profile heatmap
# -----------------------------------------------------------------------
# Indicators are arranged from lower to higher eta-squared from left to
# right, placing the strongest separators toward the right side.

heatmap_order <- eta_squared |>
  dplyr::filter(
    !is.na(eta_squared)
  ) |>
  dplyr::arrange(
    eta_squared
  ) |>
  dplyr::pull(
    variable
  )

heatmap_long <- cluster_profile_long |>
  dplyr::filter(
    variable %in% heatmap_order
  ) |>
  dplyr::mutate(
    variable = factor(
      variable,
      levels = heatmap_order
    ),
    cluster = factor(
      cluster,
      levels = levels(
        cluster_membership$cluster
      )
    )
  )

maximum_absolute_z <- max(
  abs(heatmap_long$z_mean),
  na.rm = TRUE
)

p_heat <- ggplot2::ggplot(
  heatmap_long,
  ggplot2::aes(
    x = variable,
    y = cluster,
    fill = z_mean
  )
) +
  ggplot2::geom_tile(
    colour = "white",
    linewidth = 0.3
  ) +
  ggplot2::scale_fill_gradient2(
    midpoint = 0,
    limits = c(
      -maximum_absolute_z,
      maximum_absolute_z
    ),
    oob = scales::squish
  ) +
  ggplot2::labs(
    title = "Standardized NFHS-6 indicator profiles by cluster",
    subtitle = paste0(
      "Primary solution: ",
      primary_solution_id,
      "; n = ",
      nrow(profile_data),
      " States/UTs"
    ),
    x = NULL,
    y = "Cluster",
    fill = "Mean z-score",
    caption = paste0(
      "Positive values indicate levels above the overall State/UT mean; ",
      "the public-health interpretation depends on indicator direction. ",
      "Indicators are ordered by eta-squared."
    )
  ) +
  ggplot2::theme_minimal(
    base_size = 11
  ) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(
      angle = 60,
      hjust = 1,
      vjust = 1
    ),
    axis.text.y = ggplot2::element_text(
      face = "bold"
    ),
    panel.grid = ggplot2::element_blank(),
    plot.title.position = "plot",
    legend.position = "right"
  )

ggplot2::ggsave(
  filename = file.path(
    figure_dir,
    "cluster_profile_heatmap.png"
  ),
  plot = p_heat,
  width = 14,
  height = 6.5,
  dpi = 300,
  bg = "white"
)

ggplot2::ggsave(
  filename = file.path(
    figure_dir,
    "cluster_profile_heatmap.pdf"
  ),
  plot = p_heat,
  width = 14,
  height = 6.5,
  device = grDevices::cairo_pdf
)

# -----------------------------------------------------------------------
# 17. Heatmap of top separating indicators
# -----------------------------------------------------------------------

top_heatmap_variables <- top_separating_indicators |>
  dplyr::pull(
    variable
  )

top_heatmap_order <- rev(
  top_heatmap_variables
)

top_heatmap_long <- cluster_profile_long |>
  dplyr::filter(
    variable %in% top_heatmap_variables
  ) |>
  dplyr::mutate(
    variable = factor(
      variable,
      levels = top_heatmap_order
    ),
    cluster = factor(
      cluster,
      levels = levels(
        cluster_membership$cluster
      )
    )
  )

top_maximum_absolute_z <- max(
  abs(top_heatmap_long$z_mean),
  na.rm = TRUE
)

p_heat_top <- ggplot2::ggplot(
  top_heatmap_long,
  ggplot2::aes(
    x = variable,
    y = cluster,
    fill = z_mean
  )
) +
  ggplot2::geom_tile(
    colour = "white",
    linewidth = 0.4
  ) +
  ggplot2::scale_fill_gradient2(
    midpoint = 0,
    limits = c(
      -top_maximum_absolute_z,
      top_maximum_absolute_z
    ),
    oob = scales::squish
  ) +
  ggplot2::labs(
    title = "Leading indicators distinguishing the NFHS-6 clusters",
    subtitle = paste0(
      "Top ",
      length(top_heatmap_variables),
      " indicators ranked by eta-squared"
    ),
    x = NULL,
    y = "Cluster",
    fill = "Mean z-score",
    caption = paste0(
      "Positive values indicate levels above the overall State/UT mean; ",
      "interpretation depends on whether higher indicator values are ",
      "favourable or unfavourable."
    )
  ) +
  ggplot2::theme_minimal(
    base_size = 11
  ) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(
      angle = 55,
      hjust = 1,
      vjust = 1
    ),
    axis.text.y = ggplot2::element_text(
      face = "bold"
    ),
    panel.grid = ggplot2::element_blank(),
    plot.title.position = "plot",
    legend.position = "right"
  )

ggplot2::ggsave(
  filename = file.path(
    figure_dir,
    "cluster_profile_heatmap_top_indicators.png"
  ),
  plot = p_heat_top,
  width = 11,
  height = 5.5,
  dpi = 300,
  bg = "white"
)

ggplot2::ggsave(
  filename = file.path(
    figure_dir,
    "cluster_profile_heatmap_top_indicators.pdf"
  ),
  plot = p_heat_top,
  width = 11,
  height = 5.5,
  device = grDevices::cairo_pdf
)

# -----------------------------------------------------------------------
# 18. Eta-squared ranking plot
# -----------------------------------------------------------------------

eta_plot_data <- eta_squared |>
  dplyr::filter(
    !is.na(eta_squared)
  ) |>
  dplyr::slice_head(
    n = 20L
  ) |>
  dplyr::mutate(
    variable = forcats::fct_reorder(
      variable,
      eta_squared
    )
  )

p_eta <- ggplot2::ggplot(
  eta_plot_data,
  ggplot2::aes(
    x = eta_squared,
    y = variable
  )
) +
  ggplot2::geom_col() +
  ggplot2::labs(
    title = "Indicators contributing most strongly to cluster separation",
    subtitle = "Descriptive eta-squared values for the primary three-cluster solution",
    x = "Eta-squared",
    y = NULL,
    caption = paste0(
      "Eta-squared is used descriptively because cluster membership was ",
      "derived from the same indicator dataset."
    )
  ) +
  ggplot2::scale_x_continuous(
    limits = c(
      0,
      max(
        eta_plot_data$eta_squared,
        na.rm = TRUE
      ) * 1.05
    ),
    labels = scales::label_number(
      accuracy = 0.01
    )
  ) +
  ggplot2::theme_minimal(
    base_size = 11
  ) +
  ggplot2::theme(
    panel.grid.major.y = ggplot2::element_blank(),
    plot.title.position = "plot"
  )

ggplot2::ggsave(
  filename = file.path(
    figure_dir,
    "cluster_indicator_eta_squared.png"
  ),
  plot = p_eta,
  width = 9,
  height = 7,
  dpi = 300,
  bg = "white"
)

ggplot2::ggsave(
  filename = file.path(
    figure_dir,
    "cluster_indicator_eta_squared.pdf"
  ),
  plot = p_eta,
  width = 9,
  height = 7,
  device = grDevices::cairo_pdf
)

# -----------------------------------------------------------------------
# 19. Save complete characterization object
# -----------------------------------------------------------------------

cluster_characterization <- list(

  analysis_date = Sys.Date(),

  primary_solution_id = primary_solution_id,

  solution_id_source = solution_source,

  number_of_units = nrow(
    profile_data
  ),

  number_of_clusters = number_of_clusters,

  number_of_indicators = length(
    characterization_vars
  ),

  indicator_variable_source = variable_source,

  indicator_variables = characterization_vars,

  membership = cluster_state_membership,

  cluster_sizes = cluster_sizes,

  region_distribution = region_distribution,

  imputation_log = missing_before_imputation,

  raw_means = cluster_raw_means,

  raw_medians = cluster_raw_medians,

  raw_standard_deviations =
    cluster_raw_standard_deviations,

  standardization_parameters =
    standardization_parameters,

  standardized_profiles = cluster_z_means,

  eta_squared = eta_squared,

  top_separating_indicators =
    top_separating_indicators,

  top_indicators_by_cluster =
    top_indicators_by_cluster,

  profile_data = profile_data
)

saveRDS(
  cluster_characterization,
  file.path(
    processed_dir,
    "cluster_characterization.rds"
  )
)

# -----------------------------------------------------------------------
# 20. Completion summary
# -----------------------------------------------------------------------

message(
  "\nCluster characterization complete.",
  "\nPrimary solution: ",
  primary_solution_id,
  "\nStates/UTs characterized: ",
  nrow(profile_data),
  "\nClusters: ",
  number_of_clusters,
  "\nCluster sizes: ",
  paste(
    paste0(
      names(cluster_count_vector),
      "=",
      as.integer(cluster_count_vector)
    ),
    collapse = ", "
  ),
  "\nIndicators characterized: ",
  length(characterization_vars),
  "\nRemaining missing values: 0",
  "\n\nAssign substantive cluster names only after reviewing:",
  "\n  1. original-scale means and medians;",
  "\n  2. standardized profiles;",
  "\n  3. top distinguishing indicators;",
  "\n  4. State/UT membership;",
  "\n  5. indicator direction and public-health meaning."
)
