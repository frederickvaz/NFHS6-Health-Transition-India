# R/07_dimension_reduction.R --------------------------------------------
# Purpose:
# Assess suitability for principal component analysis and perform PCA
# using all 30 retained NFHS-6 indicators.
#
# Outputs:
# - KMO statistics
# - Bartlett's test
# - Parallel analysis
# - Scree plot
# - Eigenvalues and explained variance
# - PCA loadings
# - Communalities
# - Variable contributions
# - Variable cos2 values
# - State/UT component scores
# - PCA biplots and loading plots
# - Saved PCA object for clustering
#
# Important:
# - All candidate indicators are retained.
# - Indicators are standardized before PCA.
# - Sparse missing observations are handled explicitly and documented.
# - The raw Excel workbook is never modified.

# -----------------------------------------------------------------------
# 1. Run prerequisite script
# -----------------------------------------------------------------------

source(here::here("R", "06_variable_assessment.R"))

message("Starting dimension-reduction analysis...")

# -----------------------------------------------------------------------
# 2. Confirm required objects
# -----------------------------------------------------------------------

required_objects <- c(
  "nfhs_clean",
  "indicator_vars",
  "variable_assessment_object"
)

missing_objects <- required_objects[
  !vapply(required_objects, exists, logical(1), inherits = TRUE)
]

if (length(missing_objects) > 0L) {
  stop(
    "Required objects are unavailable: ",
    paste(missing_objects, collapse = ", "),
    ". Run the preceding scripts first."
  )
}

missing_indicator_columns <- setdiff(
  indicator_vars,
  names(nfhs_clean)
)

if (length(missing_indicator_columns) > 0L) {
  stop(
    "The following retained indicators are missing from nfhs_clean: ",
    paste(missing_indicator_columns, collapse = ", ")
  )
}

# -----------------------------------------------------------------------
# 3. Set analysis options
# -----------------------------------------------------------------------

# All 30 indicators are retained by substantive decision.
retained_vars <- indicator_vars

if (length(retained_vars) != 30L) {
  warning(
    "The current retained indicator set contains ",
    length(retained_vars),
    " variables rather than 30. Review indicator_vars."
  )
}

# Missing-data strategy:
# "median"        = median imputation, retaining all States/UTs
# "complete_case" = retain only States/UTs with no missing indicators
#
# Median imputation is used by default because missingness is sparse and
# the clustering analysis should ideally retain all States/UTs.

if (!exists("PCA_MISSING_STRATEGY", inherits = TRUE)) {
  PCA_MISSING_STRATEGY <- "median"
  warning(
    "PCA_MISSING_STRATEGY was not found in 00_config.R. ",
    "Using median imputation."
  )
}

allowed_missing_strategies <- c(
  "median",
  "complete_case"
)

if (!PCA_MISSING_STRATEGY %in% allowed_missing_strategies) {
  stop(
    "PCA_MISSING_STRATEGY must be either 'median' or ",
    "'complete_case'."
  )
}

# Parallel-analysis settings
if (!exists("PARALLEL_ANALYSIS_ITERATIONS", inherits = TRUE)) {
  PARALLEL_ANALYSIS_ITERATIONS <- 1000L
}

if (!exists("PARALLEL_ANALYSIS_QUANTILE", inherits = TRUE)) {
  PARALLEL_ANALYSIS_QUANTILE <- 0.95
}

if (!exists("PCA_SEED", inherits = TRUE)) {
  PCA_SEED <- 2026L
}

set.seed(PCA_SEED)

# -----------------------------------------------------------------------
# 4. Create output directories
# -----------------------------------------------------------------------

output_directories <- c(
  here::here("outputs", "tables"),
  here::here("outputs", "figures"),
  here::here("outputs", "supplementary"),
  here::here("data", "processed")
)

purrr::walk(
  output_directories,
  dir.create,
  recursive = TRUE,
  showWarnings = FALSE
)

# -----------------------------------------------------------------------
# 5. Prepare retained indicator data
# -----------------------------------------------------------------------

pca_source_data <- nfhs_clean |>
  dplyr::select(
    State,
    dplyr::any_of("Region"),
    dplyr::all_of(retained_vars)
  )

indicator_data_raw <- pca_source_data |>
  dplyr::select(dplyr::all_of(retained_vars))

# Confirm that retained indicators are numeric
non_numeric_indicators <- retained_vars[
  !vapply(
    indicator_data_raw,
    is.numeric,
    logical(1)
  )
]

if (length(non_numeric_indicators) > 0L) {
  stop(
    "The following retained indicators are not numeric: ",
    paste(non_numeric_indicators, collapse = ", ")
  )
}

# -----------------------------------------------------------------------
# 6. Handle missing data
# -----------------------------------------------------------------------

missing_before <- purrr::map_dfr(
  retained_vars,
  function(variable_name) {
    tibble::tibble(
      variable = variable_name,
      missing_n = sum(
        is.na(indicator_data_raw[[variable_name]])
      ),
      missing_percent = round(
        100 *
          mean(is.na(indicator_data_raw[[variable_name]])),
        2
      )
    )
  }
)

imputation_log <- tibble::tibble()

if (PCA_MISSING_STRATEGY == "complete_case") {

  complete_rows <- stats::complete.cases(indicator_data_raw)

  pca_metadata <- pca_source_data[
    complete_rows,
    c("State", intersect("Region", names(pca_source_data))),
    drop = FALSE
  ]

  pca_data <- indicator_data_raw[
    complete_rows,
    ,
    drop = FALSE
  ]

  excluded_units <- pca_source_data$State[!complete_rows]

  if (length(excluded_units) > 0L) {
    warning(
      length(excluded_units),
      " geographic units were excluded because of missing data: ",
      paste(excluded_units, collapse = ", ")
    )
  }

  imputation_log <- tibble::tibble(
    State = character(),
    variable = character(),
    original_value = numeric(),
    imputed_value = numeric(),
    method = character()
  )

} else {

  pca_metadata <- pca_source_data |>
    dplyr::select(
      State,
      dplyr::any_of("Region")
    )

  pca_data <- indicator_data_raw

  imputation_records <- list()

  record_index <- 1L

  for (variable_name in retained_vars) {

    missing_rows <- which(
      is.na(pca_data[[variable_name]])
    )

    if (length(missing_rows) > 0L) {

      median_value <- stats::median(
        pca_data[[variable_name]],
        na.rm = TRUE
      )

      if (!is.finite(median_value)) {
        stop(
          "Median imputation failed for ",
          variable_name,
          " because no valid observations were available."
        )
      }

      imputation_records[[record_index]] <- tibble::tibble(
        State = pca_metadata$State[missing_rows],
        variable = variable_name,
        original_value = NA_real_,
        imputed_value = median_value,
        method = "Indicator median"
      )

      pca_data[[variable_name]][missing_rows] <- median_value

      record_index <- record_index + 1L
    }
  }

  imputation_log <- dplyr::bind_rows(
    imputation_records
  )

  excluded_units <- character()
}

if (anyNA(pca_data)) {
  stop(
    "Missing values remain after applying the selected ",
    "missing-data strategy."
  )
}

n_units <- nrow(pca_data)
n_variables <- ncol(pca_data)

if (n_units <= n_variables) {
  warning(
    "The number of geographic units (",
    n_units,
    ") is close to or lower than the number of indicators (",
    n_variables,
    "). PCA results should be interpreted cautiously and ",
    "supported by sensitivity analysis."
  )
}

# -----------------------------------------------------------------------
# 7. Standardize indicators
# -----------------------------------------------------------------------

pca_scaled <- scale(
  pca_data,
  center = TRUE,
  scale = TRUE
)

pca_scaled <- as.data.frame(pca_scaled)

rownames(pca_scaled) <- pca_metadata$State

scaling_parameters <- tibble::tibble(
  variable = retained_vars,
  original_mean = attr(
    as.matrix(pca_scaled),
    "scaled:center"
  ),
  original_sd = attr(
    as.matrix(pca_scaled),
    "scaled:scale"
  )
)

# scale() attributes can be lost after conversion to a data frame.
# Therefore obtain parameters directly from the original data.

scaling_parameters <- tibble::tibble(
  variable = retained_vars,
  original_mean = vapply(
    pca_data,
    mean,
    numeric(1)
  ),
  original_sd = vapply(
    pca_data,
    stats::sd,
    numeric(1)
  )
)

# Check for indicators with zero standard deviation
zero_sd_variables <- scaling_parameters |>
  dplyr::filter(
    is.na(original_sd) |
      original_sd == 0
  )

if (nrow(zero_sd_variables) > 0L) {
  stop(
    "The following variables cannot be standardized because ",
    "their standard deviation is zero: ",
    paste(zero_sd_variables$variable, collapse = ", ")
  )
}

# -----------------------------------------------------------------------
# 8. Correlation matrix for PCA
# -----------------------------------------------------------------------

pca_cor_matrix <- stats::cor(
  pca_data,
  use = "complete.obs",
  method = "pearson"
)

cor_determinant <- det(pca_cor_matrix)

cor_eigenvalues <- eigen(
  pca_cor_matrix,
  symmetric = TRUE,
  only.values = TRUE
)$values

minimum_correlation_eigenvalue <- min(
  cor_eigenvalues
)

if (minimum_correlation_eigenvalue <= 0) {
  warning(
    "The correlation matrix is not strictly positive definite. ",
    "KMO or Bartlett calculations may be unstable because of ",
    "very high correlations or the small sample size."
  )
}

# -----------------------------------------------------------------------
# 9. KMO measure of sampling adequacy
# -----------------------------------------------------------------------

kmo_result <- tryCatch(
  psych::KMO(pca_cor_matrix),
  error = function(e) {
    warning(
      "KMO calculation failed: ",
      conditionMessage(e)
    )
    NULL
  }
)

if (!is.null(kmo_result)) {

  overall_kmo <- as.numeric(
    kmo_result$MSA
  )

  individual_kmo <- tibble::tibble(
    variable = names(kmo_result$MSAi),
    KMO_MSA = as.numeric(kmo_result$MSAi)
  ) |>
    dplyr::mutate(
      KMO_interpretation = dplyr::case_when(
        KMO_MSA >= 0.90 ~ "Marvelous",
        KMO_MSA >= 0.80 ~ "Meritorious",
        KMO_MSA >= 0.70 ~ "Middling",
        KMO_MSA >= 0.60 ~ "Mediocre",
        KMO_MSA >= 0.50 ~ "Miserable",
        TRUE ~ "Unacceptable"
      )
    ) |>
    dplyr::arrange(KMO_MSA)

  overall_kmo_table <- tibble::tibble(
    statistic = "Overall KMO MSA",
    value = overall_kmo,
    interpretation = dplyr::case_when(
      overall_kmo >= 0.90 ~ "Marvelous",
      overall_kmo >= 0.80 ~ "Meritorious",
      overall_kmo >= 0.70 ~ "Middling",
      overall_kmo >= 0.60 ~ "Mediocre",
      overall_kmo >= 0.50 ~ "Miserable",
      TRUE ~ "Unacceptable"
    )
  )

} else {

  overall_kmo <- NA_real_

  individual_kmo <- tibble::tibble(
    variable = retained_vars,
    KMO_MSA = NA_real_,
    KMO_interpretation = "Not calculated"
  )

  overall_kmo_table <- tibble::tibble(
    statistic = "Overall KMO MSA",
    value = NA_real_,
    interpretation = "Calculation failed"
  )
}

# -----------------------------------------------------------------------
# 10. Bartlett's test of sphericity
# -----------------------------------------------------------------------

bartlett_result <- tryCatch(
  psych::cortest.bartlett(
    pca_cor_matrix,
    n = n_units
  ),
  error = function(e) {
    warning(
      "Bartlett's test failed: ",
      conditionMessage(e)
    )
    NULL
  }
)

if (!is.null(bartlett_result)) {

  bartlett_table <- tibble::tibble(
    test = "Bartlett's test of sphericity",
    chi_square = as.numeric(
      bartlett_result$chisq
    ),
    degrees_of_freedom = as.numeric(
      bartlett_result$df
    ),
    p_value = as.numeric(
      bartlett_result$p.value
    ),
    interpretation = dplyr::if_else(
      bartlett_result$p.value < 0.05,
      "Correlation matrix differs significantly from an identity matrix",
      "Insufficient evidence that the correlation matrix differs from an identity matrix"
    )
  )

} else {

  bartlett_table <- tibble::tibble(
    test = "Bartlett's test of sphericity",
    chi_square = NA_real_,
    degrees_of_freedom = NA_real_,
    p_value = NA_real_,
    interpretation = "Calculation failed"
  )
}

# -----------------------------------------------------------------------
# 11. Parallel analysis
# -----------------------------------------------------------------------

set.seed(PCA_SEED)

parallel_result <- tryCatch(
  psych::fa.parallel(
    pca_scaled,
    fa = "pc",
    n.iter = PARALLEL_ANALYSIS_ITERATIONS,
    quant = PARALLEL_ANALYSIS_QUANTILE,
    plot = FALSE,
    error.bars = FALSE,
    sim = TRUE
  ),
  error = function(e) {
    warning(
      "Parallel analysis failed: ",
      conditionMessage(e)
    )
    NULL
  }
)

if (!is.null(parallel_result)) {

  parallel_components <- parallel_result$ncomp

  observed_parallel_values <- parallel_result$pc.values

  simulated_parallel_values <- parallel_result$pc.sim

  parallel_analysis_table <- tibble::tibble(
    component = seq_along(observed_parallel_values),
    observed_eigenvalue = observed_parallel_values,
    simulated_eigenvalue = simulated_parallel_values,
    retain_parallel = observed_eigenvalue >
      simulated_eigenvalue
  )

} else {

  parallel_components <- NA_integer_

  parallel_analysis_table <- tibble::tibble(
    component = integer(),
    observed_eigenvalue = numeric(),
    simulated_eigenvalue = numeric(),
    retain_parallel = logical()
  )
}

# -----------------------------------------------------------------------
# 12. Principal component analysis
# -----------------------------------------------------------------------

pca_model <- stats::prcomp(
  pca_data,
  center = TRUE,
  scale. = TRUE,
  retx = TRUE
)

component_sd <- pca_model$sdev
eigenvalues <- component_sd^2

variance_explained <- (
  eigenvalues /
    sum(eigenvalues)
) * 100

cumulative_variance <- cumsum(
  variance_explained
)

eigenvalue_table <- tibble::tibble(
  component_number = seq_along(eigenvalues),
  component = paste0(
    "PC",
    component_number
  ),
  eigenvalue = eigenvalues,
  variance_percent = variance_explained,
  cumulative_variance_percent = cumulative_variance,
  retain_kaiser = eigenvalue > 1
)

if (nrow(parallel_analysis_table) > 0L) {

  eigenvalue_table <- eigenvalue_table |>
    dplyr::left_join(
      parallel_analysis_table |>
        dplyr::select(
          component_number = component,
          simulated_eigenvalue,
          retain_parallel
        ),
      by = "component_number"
    )

} else {

  eigenvalue_table <- eigenvalue_table |>
    dplyr::mutate(
      simulated_eigenvalue = NA_real_,
      retain_parallel = NA
    )
}

# -----------------------------------------------------------------------
# 13. Determine number of components to retain
# -----------------------------------------------------------------------

kaiser_components <- sum(
  eigenvalues > 1
)

variance_70_components <- which(
  cumulative_variance >= 70
)[1]

variance_80_components <- which(
  cumulative_variance >= 80
)[1]

if (!is.na(parallel_components) &&
    parallel_components >= 1L) {

  recommended_components <- parallel_components
  retention_method <- "Parallel analysis"

} else {

  recommended_components <- max(
    1L,
    kaiser_components
  )

  retention_method <- "Kaiser criterion fallback"
}

if (recommended_components >= n_variables) {
  recommended_components <- n_variables - 1L
}

message(
  "Recommended number of components: ",
  recommended_components,
  " using ",
  retention_method,
  "."
)

# -----------------------------------------------------------------------
# 14. PCA loadings
# -----------------------------------------------------------------------

loading_matrix <- pca_model$rotation

loading_table <- as.data.frame(
  loading_matrix
) |>
  tibble::rownames_to_column(
    "variable"
  ) |>
  tibble::as_tibble()

loading_long <- loading_table |>
  tidyr::pivot_longer(
    cols = dplyr::starts_with("PC"),
    names_to = "component",
    values_to = "loading"
  ) |>
  dplyr::mutate(
    absolute_loading = abs(loading),
    loading_direction = dplyr::case_when(
      loading > 0 ~ "Positive",
      loading < 0 ~ "Negative",
      TRUE ~ "Zero"
    )
  )

# -----------------------------------------------------------------------
# 15. Variable contributions
# -----------------------------------------------------------------------

# Contribution is based on squared loadings, normalized to 100% within
# each principal component.

variable_contribution_long <- loading_long |>
  dplyr::group_by(component) |>
  dplyr::mutate(
    squared_loading = loading^2,
    contribution_percent =
      100 * squared_loading /
      sum(squared_loading)
  ) |>
  dplyr::ungroup() |>
  dplyr::arrange(
    component,
    dplyr::desc(contribution_percent)
  )

variable_contribution_wide <- variable_contribution_long |>
  dplyr::select(
    variable,
    component,
    contribution_percent
  ) |>
  tidyr::pivot_wider(
    names_from = component,
    values_from = contribution_percent,
    names_prefix = "Contribution_"
  )

# -----------------------------------------------------------------------
# 16. Communalities
# -----------------------------------------------------------------------

retained_component_names <- paste0(
  "PC",
  seq_len(recommended_components)
)

retained_loading_matrix <- loading_matrix[
  ,
  retained_component_names,
  drop = FALSE
]

communalities <- rowSums(
  retained_loading_matrix^2
)

communality_table <- tibble::tibble(
  variable = names(communalities),
  retained_components = recommended_components,
  communality = as.numeric(communalities),
  uniqueness = 1 - communality,
  communality_interpretation = dplyr::case_when(
    communality >= 0.70 ~ "Well represented",
    communality >= 0.50 ~ "Adequately represented",
    communality >= 0.30 ~ "Weakly represented",
    TRUE ~ "Poorly represented"
  )
) |>
  dplyr::arrange(
    communality
  )

# -----------------------------------------------------------------------
# 17. Variable cos2
# -----------------------------------------------------------------------

# For standardized variables, the coordinate of a variable on a
# component equals loading multiplied by the component standard
# deviation.

variable_coordinates <- sweep(
  loading_matrix,
  MARGIN = 2,
  STATS = pca_model$sdev,
  FUN = "*"
)

variable_cos2 <- variable_coordinates^2

variable_cos2_long <- as.data.frame(
  variable_cos2
) |>
  tibble::rownames_to_column(
    "variable"
  ) |>
  tibble::as_tibble() |>
  tidyr::pivot_longer(
    cols = dplyr::starts_with("PC"),
    names_to = "component",
    values_to = "cos2"
  ) |>
  dplyr::arrange(
    component,
    dplyr::desc(cos2)
  )

# -----------------------------------------------------------------------
# 18. State/UT PCA scores
# -----------------------------------------------------------------------

score_table <- as.data.frame(
  pca_model$x
) |>
  tibble::rownames_to_column(
    "row_id"
  ) |>
  tibble::as_tibble() |>
  dplyr::mutate(
    row_id = as.integer(row_id)
  ) |>
  dplyr::bind_cols(
    pca_metadata
  ) |>
  dplyr::select(
    State,
    dplyr::any_of("Region"),
    dplyr::starts_with("PC")
  )

retained_score_table <- score_table |>
  dplyr::select(
    State,
    dplyr::any_of("Region"),
    dplyr::all_of(retained_component_names)
  )

# -----------------------------------------------------------------------
# 19. Component interpretation table
# -----------------------------------------------------------------------

component_interpretation_table <- variable_contribution_long |>
  dplyr::filter(
    component %in% retained_component_names
  ) |>
  dplyr::group_by(component) |>
  dplyr::slice_max(
    order_by = absolute_loading,
    n = 10,
    with_ties = FALSE
  ) |>
  dplyr::ungroup() |>
  dplyr::select(
    component,
    variable,
    loading,
    absolute_loading,
    contribution_percent
  ) |>
  dplyr::arrange(
    component,
    dplyr::desc(absolute_loading)
  )

# -----------------------------------------------------------------------
# 20. Scree plot
# -----------------------------------------------------------------------

scree_plot <- ggplot2::ggplot(
  eigenvalue_table,
  ggplot2::aes(
    x = component_number,
    y = eigenvalue
  )
) +
  ggplot2::geom_line(
    linewidth = 0.8
  ) +
  ggplot2::geom_point(
    size = 2.4
  ) +
  ggplot2::geom_hline(
    yintercept = 1,
    linetype = "dashed",
    linewidth = 0.6
  ) +
  ggplot2::scale_x_continuous(
    breaks = seq_len(
      nrow(eigenvalue_table)
    )
  ) +
  ggplot2::labs(
    title = "Scree plot of NFHS-6 principal components",
    subtitle = "Dashed horizontal line represents the Kaiser eigenvalue criterion",
    x = "Principal component",
    y = "Eigenvalue"
  ) +
  ggplot2::theme(
    plot.title.position = "plot",
    axis.text.x = ggplot2::element_text(
      angle = 90,
      vjust = 0.5,
      hjust = 1
    )
  )

ggplot2::ggsave(
  filename = here::here(
    "outputs",
    "figures",
    "pca_scree_plot.png"
  ),
  plot = scree_plot,
  width = 10,
  height = 6,
  units = "in",
  dpi = 300
)

# -----------------------------------------------------------------------
# 21. Parallel-analysis plot
# -----------------------------------------------------------------------

if (nrow(parallel_analysis_table) > 0L) {

  parallel_plot_data <- parallel_analysis_table |>
    dplyr::select(
      component,
      observed_eigenvalue,
      simulated_eigenvalue
    ) |>
    tidyr::pivot_longer(
      cols = c(
        observed_eigenvalue,
        simulated_eigenvalue
      ),
      names_to = "eigenvalue_type",
      values_to = "eigenvalue"
    ) |>
    dplyr::mutate(
      eigenvalue_type = dplyr::recode(
        eigenvalue_type,
        observed_eigenvalue = "Observed data",
        simulated_eigenvalue = "Parallel-analysis reference"
      )
    )

  parallel_plot <- ggplot2::ggplot(
    parallel_plot_data,
    ggplot2::aes(
      x = component,
      y = eigenvalue,
      linetype = eigenvalue_type,
      shape = eigenvalue_type
    )
  ) +
    ggplot2::geom_line(
      linewidth = 0.8
    ) +
    ggplot2::geom_point(
      size = 2.4
    ) +
    ggplot2::scale_x_continuous(
      breaks = seq_len(
        max(parallel_plot_data$component)
      )
    ) +
    ggplot2::labs(
      title = "Parallel analysis for principal component retention",
      subtitle = paste0(
        "Recommended components: ",
        recommended_components
      ),
      x = "Principal component",
      y = "Eigenvalue",
      linetype = NULL,
      shape = NULL
    ) +
    ggplot2::theme(
      plot.title.position = "plot",
      legend.position = "bottom",
      axis.text.x = ggplot2::element_text(
        angle = 90,
        vjust = 0.5,
        hjust = 1
      )
    )

  ggplot2::ggsave(
    filename = here::here(
      "outputs",
      "figures",
      "pca_parallel_analysis.png"
    ),
    plot = parallel_plot,
    width = 10,
    height = 6,
    units = "in",
    dpi = 300
  )
}

# -----------------------------------------------------------------------
# 22. Explained-variance plot
# -----------------------------------------------------------------------

explained_variance_plot <- eigenvalue_table |>
  dplyr::slice_head(
    n = min(
      15L,
      nrow(eigenvalue_table)
    )
  ) |>
  ggplot2::ggplot(
    ggplot2::aes(
      x = component,
      y = variance_percent
    )
  ) +
  ggplot2::geom_col() +
  ggplot2::geom_text(
    ggplot2::aes(
      label = sprintf(
        "%.1f%%",
        variance_percent
      )
    ),
    vjust = -0.3,
    size = 3
  ) +
  ggplot2::labs(
    title = "Variance explained by principal components",
    x = "Principal component",
    y = "Variance explained (%)"
  ) +
  ggplot2::theme(
    plot.title.position = "plot"
  )

ggplot2::ggsave(
  filename = here::here(
    "outputs",
    "figures",
    "pca_variance_explained.png"
  ),
  plot = explained_variance_plot,
  width = 10,
  height = 6,
  units = "in",
  dpi = 300
)

# -----------------------------------------------------------------------
# 23. Variable loading plot for PC1 and PC2
# -----------------------------------------------------------------------

if (ncol(variable_coordinates) >= 2L) {

  loading_plot_data <- tibble::tibble(
    variable = rownames(variable_coordinates),
    PC1 = variable_coordinates[, 1],
    PC2 = variable_coordinates[, 2]
  )

  loading_plot <- ggplot2::ggplot(
    loading_plot_data,
    ggplot2::aes(
      x = PC1,
      y = PC2,
      label = variable
    )
  ) +
    ggplot2::geom_hline(
      yintercept = 0,
      linewidth = 0.4
    ) +
    ggplot2::geom_vline(
      xintercept = 0,
      linewidth = 0.4
    ) +
    ggplot2::geom_segment(
      ggplot2::aes(
        x = 0,
        y = 0,
        xend = PC1,
        yend = PC2
      ),
      arrow = grid::arrow(
        length = grid::unit(
          0.15,
          "cm"
        )
      ),
      linewidth = 0.5
    ) +
    ggrepel::geom_text_repel(
      size = 3,
      max.overlaps = Inf
    ) +
    ggplot2::coord_equal() +
    ggplot2::labs(
      title = "PCA variable loading plot",
      subtitle = "Indicator coordinates on the first two principal components",
      x = paste0(
        "PC1 (",
        sprintf(
          "%.1f",
          variance_explained[1]
        ),
        "%)"
      ),
      y = paste0(
        "PC2 (",
        sprintf(
          "%.1f",
          variance_explained[2]
        ),
        "%)"
      )
    ) +
    ggplot2::theme(
      plot.title.position = "plot"
    )

  ggplot2::ggsave(
    filename = here::here(
      "outputs",
      "figures",
      "pca_variable_loading_plot_PC1_PC2.png"
    ),
    plot = loading_plot,
    width = 11,
    height = 9,
    units = "in",
    dpi = 300
  )
}

# -----------------------------------------------------------------------
# 24. State/UT score plot for PC1 and PC2
# -----------------------------------------------------------------------

if (ncol(pca_model$x) >= 2L) {

  state_score_plot_data <- score_table |>
    dplyr::select(
      State,
      dplyr::any_of("Region"),
      PC1,
      PC2
    )

  state_score_plot <- ggplot2::ggplot(
    state_score_plot_data,
    ggplot2::aes(
      x = PC1,
      y = PC2,
      label = State
    )
  ) +
    ggplot2::geom_hline(
      yintercept = 0,
      linewidth = 0.4
    ) +
    ggplot2::geom_vline(
      xintercept = 0,
      linewidth = 0.4
    ) +
    ggplot2::geom_point(
      size = 2.4
    ) +
    ggrepel::geom_text_repel(
      size = 3,
      max.overlaps = Inf
    ) +
    ggplot2::labs(
      title = "State and Union Territory PCA score plot",
      subtitle = "NFHS-6 health-transition indicators",
      x = paste0(
        "PC1 (",
        sprintf(
          "%.1f",
          variance_explained[1]
        ),
        "%)"
      ),
      y = paste0(
        "PC2 (",
        sprintf(
          "%.1f",
          variance_explained[2]
        ),
        "%)"
      )
    ) +
    ggplot2::theme(
      plot.title.position = "plot"
    )

  ggplot2::ggsave(
    filename = here::here(
      "outputs",
      "figures",
      "pca_state_score_plot_PC1_PC2.png"
    ),
    plot = state_score_plot,
    width = 11,
    height = 9,
    units = "in",
    dpi = 300
  )
}

# -----------------------------------------------------------------------
# 25. PCA biplot
# -----------------------------------------------------------------------

if (ncol(pca_model$x) >= 2L) {

  biplot_figure <- factoextra::fviz_pca_biplot(
    pca_model,
    repel = TRUE,
    label = "var",
    habillage = if (
      "Region" %in% names(pca_metadata)
    ) {
      pca_metadata$Region
    } else {
      "none"
    },
    addEllipses = FALSE,
    pointsize = 2,
    labelsize = 3
  ) +
    ggplot2::labs(
      title = "PCA biplot of NFHS-6 health-transition indicators"
    ) +
    ggplot2::theme(
      plot.title.position = "plot",
      legend.position = "bottom"
    )

  ggplot2::ggsave(
    filename = here::here(
      "outputs",
      "figures",
      "pca_biplot_PC1_PC2.png"
    ),
    plot = biplot_figure,
    width = 12,
    height = 9,
    units = "in",
    dpi = 300
  )
}

# -----------------------------------------------------------------------
# 26. Top contributor plots for retained components
# -----------------------------------------------------------------------

components_to_plot <- seq_len(
  min(
    recommended_components,
    6L
  )
)

for (component_number in components_to_plot) {

  component_name <- paste0(
    "PC",
    component_number
  )

  top_contributors <- variable_contribution_long |>
    dplyr::filter(
      component == component_name
    ) |>
    dplyr::slice_max(
      contribution_percent,
      n = 15,
      with_ties = FALSE
    ) |>
    dplyr::mutate(
      variable = forcats::fct_reorder(
        variable,
        contribution_percent
      )
    )

  contributor_plot <- ggplot2::ggplot(
    top_contributors,
    ggplot2::aes(
      x = contribution_percent,
      y = variable
    )
  ) +
    ggplot2::geom_col() +
    ggplot2::labs(
      title = paste0(
        "Top indicator contributions to ",
        component_name
      ),
      x = "Contribution (%)",
      y = NULL
    ) +
    ggplot2::theme(
      plot.title.position = "plot"
    )

  ggplot2::ggsave(
    filename = here::here(
      "outputs",
      "figures",
      paste0(
        "pca_top_contributors_",
        component_name,
        ".png"
      )
    ),
    plot = contributor_plot,
    width = 9,
    height = 7,
    units = "in",
    dpi = 300
  )
}

# -----------------------------------------------------------------------
# 27. Export tables
# -----------------------------------------------------------------------

readr::write_csv(
  missing_before,
  here::here(
    "outputs",
    "tables",
    "pca_missingness_before_analysis.csv"
  )
)

readr::write_csv(
  imputation_log,
  here::here(
    "outputs",
    "supplementary",
    "pca_imputation_log.csv"
  )
)

readr::write_csv(
  scaling_parameters,
  here::here(
    "outputs",
    "supplementary",
    "pca_scaling_parameters.csv"
  )
)

readr::write_csv(
  overall_kmo_table,
  here::here(
    "outputs",
    "tables",
    "pca_overall_kmo.csv"
  )
)

readr::write_csv(
  individual_kmo,
  here::here(
    "outputs",
    "tables",
    "pca_individual_kmo.csv"
  )
)

readr::write_csv(
  bartlett_table,
  here::here(
    "outputs",
    "tables",
    "pca_bartlett_test.csv"
  )
)

readr::write_csv(
  eigenvalue_table,
  here::here(
    "outputs",
    "tables",
    "pca_eigenvalues_variance.csv"
  )
)

readr::write_csv(
  parallel_analysis_table,
  here::here(
    "outputs",
    "supplementary",
    "pca_parallel_analysis.csv"
  )
)

readr::write_csv(
  loading_table,
  here::here(
    "outputs",
    "tables",
    "pca_loadings_wide.csv"
  )
)

readr::write_csv(
  loading_long,
  here::here(
    "outputs",
    "supplementary",
    "pca_loadings_long.csv"
  )
)

readr::write_csv(
  variable_contribution_long,
  here::here(
    "outputs",
    "tables",
    "pca_variable_contributions_long.csv"
  )
)

readr::write_csv(
  variable_contribution_wide,
  here::here(
    "outputs",
    "supplementary",
    "pca_variable_contributions_wide.csv"
  )
)

readr::write_csv(
  communality_table,
  here::here(
    "outputs",
    "tables",
    "pca_communalities.csv"
  )
)

readr::write_csv(
  variable_cos2_long,
  here::here(
    "outputs",
    "supplementary",
    "pca_variable_cos2.csv"
  )
)

readr::write_csv(
  score_table,
  here::here(
    "outputs",
    "tables",
    "pca_all_component_scores.csv"
  )
)

readr::write_csv(
  retained_score_table,
  here::here(
    "outputs",
    "tables",
    "pca_retained_component_scores.csv"
  )
)

readr::write_csv(
  component_interpretation_table,
  here::here(
    "outputs",
    "tables",
    "pca_component_interpretation.csv"
  )
)

utils::write.csv(
  pca_cor_matrix,
  here::here(
    "outputs",
    "supplementary",
    "pca_correlation_matrix.csv"
  ),
  row.names = TRUE
)

# -----------------------------------------------------------------------
# 28. Create dimension-reduction summary
# -----------------------------------------------------------------------

dimension_reduction_summary <- c(
  "NFHS-6 DIMENSION-REDUCTION SUMMARY",
  "==================================",
  "",
  paste("Date:", Sys.Date()),
  paste("Geographic units analysed:", n_units),
  paste("Indicators retained:", n_variables),
  paste(
    "Missing-data strategy:",
    PCA_MISSING_STRATEGY
  ),
  paste(
    "Imputed observations:",
    nrow(imputation_log)
  ),
  paste(
    "Overall KMO:",
    ifelse(
      is.na(overall_kmo),
      "Not available",
      round(overall_kmo, 3)
    )
  ),
  paste(
    "Bartlett test p-value:",
    ifelse(
      is.na(bartlett_table$p_value),
      "Not available",
      format.pval(
        bartlett_table$p_value,
        digits = 4,
        eps = 0.0001
      )
    )
  ),
  paste(
    "Correlation-matrix determinant:",
    signif(
      cor_determinant,
      4
    )
  ),
  paste(
    "Minimum correlation-matrix eigenvalue:",
    signif(
      minimum_correlation_eigenvalue,
      4
    )
  ),
  paste(
    "Components suggested by Kaiser criterion:",
    kaiser_components
  ),
  paste(
    "Components suggested by parallel analysis:",
    ifelse(
      is.na(parallel_components),
      "Not available",
      parallel_components
    )
  ),
  paste(
    "Components needed to explain at least 70% variance:",
    variance_70_components
  ),
  paste(
    "Components needed to explain at least 80% variance:",
    variance_80_components
  ),
  paste(
    "Recommended components for clustering:",
    recommended_components
  ),
  paste(
    "Primary retention method:",
    retention_method
  ),
  "",
  "INTERPRETATION NOTE",
  "-------------------",
  paste(
    "All 30 indicators were retained to preserve the multidimensional",
    "and sex-specific structure of the state-level health-transition",
    "profiles. PCA was performed on standardized indicators."
  ),
  "",
  paste(
    "The final number of components should be confirmed after reviewing",
    "parallel analysis, scree plot, cumulative explained variance,",
    "component interpretability, and cluster stability."
  )
)

readr::write_lines(
  dimension_reduction_summary,
  here::here(
    "outputs",
    "tables",
    "dimension_reduction_summary.txt"
  )
)

# -----------------------------------------------------------------------
# 29. Save PCA object for downstream clustering
# -----------------------------------------------------------------------

dimension_reduction_object <- list(
  analysis_date = Sys.Date(),
  random_seed = PCA_SEED,
  retained_variables = retained_vars,
  number_of_units = n_units,
  number_of_variables = n_variables,
  missing_data_strategy = PCA_MISSING_STRATEGY,
  excluded_units = excluded_units,
  imputation_log = imputation_log,
  metadata = pca_metadata,
  original_indicator_data = pca_data,
  standardized_indicator_data = pca_scaled,
  scaling_parameters = scaling_parameters,
  correlation_matrix = pca_cor_matrix,
  correlation_determinant = cor_determinant,
  correlation_eigenvalues = cor_eigenvalues,
  KMO_result = kmo_result,
  overall_KMO = overall_kmo,
  individual_KMO = individual_kmo,
  bartlett_result = bartlett_result,
  parallel_analysis_result = parallel_result,
  parallel_analysis_table = parallel_analysis_table,
  kaiser_components = kaiser_components,
  parallel_components = parallel_components,
  components_for_70_percent = variance_70_components,
  components_for_80_percent = variance_80_components,
  recommended_components = recommended_components,
  component_retention_method = retention_method,
  pca_model = pca_model,
  eigenvalue_table = eigenvalue_table,
  loading_matrix = loading_matrix,
  loading_table = loading_table,
  variable_coordinates = variable_coordinates,
  variable_contributions = variable_contribution_long,
  variable_cos2 = variable_cos2_long,
  communalities = communality_table,
  all_component_scores = score_table,
  retained_component_scores = retained_score_table,
  component_interpretation = component_interpretation_table
)

saveRDS(
  dimension_reduction_object,
  here::here(
    "data",
    "processed",
    "dimension_reduction.rds"
  )
)

# Save the retained PCA scores separately for the clustering script
saveRDS(
  retained_score_table,
  here::here(
    "data",
    "processed",
    "pca_scores_for_clustering.rds"
  )
)

# -----------------------------------------------------------------------
# 30. Completion message
# -----------------------------------------------------------------------

message("Dimension-reduction analysis complete.")
message(
  "Recommended components: ",
  recommended_components
)
message(
  "Review the following outputs before clustering:"
)
message(
  "  outputs/tables/pca_overall_kmo.csv"
)
message(
  "  outputs/tables/pca_individual_kmo.csv"
)
message(
  "  outputs/tables/pca_bartlett_test.csv"
)
message(
  "  outputs/tables/pca_eigenvalues_variance.csv"
)
message(
  "  outputs/tables/pca_component_interpretation.csv"
)
message(
  "  outputs/figures/pca_parallel_analysis.png"
)
message(
  "  outputs/figures/pca_scree_plot.png"
)
message(
  "Do not finalize the clustering input until these diagnostics ",
  "have been reviewed."
)
