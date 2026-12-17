# R/06_variable_assessment.R ---------------------------------------------
# Purpose:
# Assess indicator missingness, variability, near-zero variance, and
# pairwise correlation redundancy before dimension reduction.
#
# Important:
# - This script does not automatically exclude indicators.
# - Statistical findings are used to create a transparent retention-
#   decision template for manual review.
# - The raw Excel workbook is never modified.

# -----------------------------------------------------------------------
# 1. Run prerequisite script
# -----------------------------------------------------------------------

source(here::here("R", "05_eda.R"))

message("Starting variable assessment...")

# -----------------------------------------------------------------------
# 2. Confirm required objects
# -----------------------------------------------------------------------

required_objects <- c("nfhs_clean", "indicator_vars")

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

if (!exists("HIGH_CORRELATION_CUTOFF", inherits = TRUE)) {
  HIGH_CORRELATION_CUTOFF <- 0.80
  warning(
    "HIGH_CORRELATION_CUTOFF was not found in 00_config.R. ",
    "Using the default value of 0.80."
  )
}

if (
  !is.numeric(HIGH_CORRELATION_CUTOFF) ||
  length(HIGH_CORRELATION_CUTOFF) != 1L ||
  is.na(HIGH_CORRELATION_CUTOFF) ||
  HIGH_CORRELATION_CUTOFF <= 0 ||
  HIGH_CORRELATION_CUTOFF >= 1
) {
  stop("HIGH_CORRELATION_CUTOFF must be a single value between 0 and 1.")
}

missing_indicator_columns <- setdiff(indicator_vars, names(nfhs_clean))

if (length(missing_indicator_columns) > 0L) {
  stop(
    "The following indicators are missing from nfhs_clean: ",
    paste(missing_indicator_columns, collapse = ", ")
  )
}

# -----------------------------------------------------------------------
# 3. Create output directories
# -----------------------------------------------------------------------

output_directories <- c(
  here::here("outputs", "tables"),
  here::here("outputs", "figures"),
  here::here("outputs", "supplementary"),
  here::here("data", "processed"),
  here::here("docs")
)

purrr::walk(
  output_directories,
  dir.create,
  recursive = TRUE,
  showWarnings = FALSE
)

# -----------------------------------------------------------------------
# 4. Prepare analysis datasets
# -----------------------------------------------------------------------

analysis_all <- nfhs_clean |>
  dplyr::select(
    State,
    dplyr::any_of("Region"),
    dplyr::all_of(indicator_vars)
  )

analysis_complete <- analysis_all |>
  dplyr::select(State, dplyr::all_of(indicator_vars)) |>
  tidyr::drop_na()

n_total_units <- nrow(analysis_all)
n_complete_units <- nrow(analysis_complete)
n_excluded_units <- n_total_units - n_complete_units

if (n_complete_units < 20L) {
  warning(
    "Only ", n_complete_units,
    " complete geographic units remain. Review missingness and consider ",
    "an explicit imputation strategy before PCA."
  )
}

message(
  "Complete-case dataset: ",
  n_complete_units,
  " of ",
  n_total_units,
  " geographic units."
)

# -----------------------------------------------------------------------
# 5. Missingness assessment
# -----------------------------------------------------------------------

missingness_table <- purrr::map_dfr(
  indicator_vars,
  function(variable_name) {

    x <- nfhs_clean[[variable_name]]
    missing_n <- sum(is.na(x))
    observed_n <- sum(!is.na(x))

    tibble::tibble(
      variable = variable_name,
      total_n = length(x),
      observed_n = observed_n,
      missing_n = missing_n,
      missing_percent = round(100 * missing_n / length(x), 2)
    )
  }
) |>
  dplyr::arrange(
    dplyr::desc(missing_percent),
    variable
  )

# -----------------------------------------------------------------------
# 6. Variability and near-zero variance assessment
# -----------------------------------------------------------------------

variance_table <- purrr::map_dfr(
  indicator_vars,
  function(variable_name) {

    x <- nfhs_clean[[variable_name]]
    x_observed <- x[!is.na(x)]

    nzv_metrics <- caret::nearZeroVar(
      data.frame(value = x_observed),
      saveMetrics = TRUE
    )

    tibble::tibble(
      variable = variable_name,
      observed_n = length(x_observed),
      unique_n = dplyr::n_distinct(x_observed),
      unique_percent = round(
        100 * dplyr::n_distinct(x_observed) / length(x_observed),
        2
      ),
      minimum = if (length(x_observed) > 0L) min(x_observed) else NA_real_,
      maximum = if (length(x_observed) > 0L) max(x_observed) else NA_real_,
      range = if (length(x_observed) > 0L) {
        max(x_observed) - min(x_observed)
      } else {
        NA_real_
      },
      mean = if (length(x_observed) > 0L) {
        mean(x_observed)
      } else {
        NA_real_
      },
      median = if (length(x_observed) > 0L) {
        stats::median(x_observed)
      } else {
        NA_real_
      },
      variance = if (length(x_observed) > 1L) {
        stats::var(x_observed)
      } else {
        NA_real_
      },
      sd = if (length(x_observed) > 1L) {
        stats::sd(x_observed)
      } else {
        NA_real_
      },
      frequency_ratio = nzv_metrics$freqRatio,
      percent_unique_nzv = nzv_metrics$percentUnique,
      zero_variance = nzv_metrics$zeroVar,
      near_zero_variance = nzv_metrics$nzv
    )
  }
)

# -----------------------------------------------------------------------
# 7. Correlation matrix
# -----------------------------------------------------------------------

correlation_data <- nfhs_clean |>
  dplyr::select(dplyr::all_of(indicator_vars))

cor_matrix <- stats::cor(
  correlation_data,
  use = "pairwise.complete.obs",
  method = "pearson"
)

# Number of complete observations available for each correlation pair
pairwise_n_matrix <- outer(
  indicator_vars,
  indicator_vars,
  Vectorize(
    function(variable_1, variable_2) {
      sum(
        stats::complete.cases(
          correlation_data[[variable_1]],
          correlation_data[[variable_2]]
        )
      )
    }
  )
)

dimnames(pairwise_n_matrix) <- list(indicator_vars, indicator_vars)

# Convert the correlation matrix into a pair-level table
cor_pairs <- as.data.frame(
  as.table(cor_matrix),
  stringsAsFactors = FALSE
) |>
  tibble::as_tibble() |>
  dplyr::rename(
    variable_1 = Var1,
    variable_2 = Var2,
    correlation = Freq
  ) |>
  dplyr::mutate(
    variable_1 = as.character(variable_1),
    variable_2 = as.character(variable_2)
  ) |>
  dplyr::filter(variable_1 < variable_2) |>
  dplyr::rowwise() |>
  dplyr::mutate(
    pairwise_complete_n = pairwise_n_matrix[
      variable_1,
      variable_2
    ],
    abs_correlation = abs(correlation),
    correlation_direction = dplyr::case_when(
      is.na(correlation) ~ NA_character_,
      correlation > 0 ~ "Positive",
      correlation < 0 ~ "Negative",
      TRUE ~ "Zero"
    ),
    correlation_strength = dplyr::case_when(
      is.na(abs_correlation) ~ NA_character_,
      abs_correlation >= 0.90 ~ "Very high",
      abs_correlation >= 0.80 ~ "High",
      abs_correlation >= 0.60 ~ "Moderate",
      abs_correlation >= 0.40 ~ "Low",
      TRUE ~ "Very low"
    )
  ) |>
  dplyr::ungroup() |>
  dplyr::arrange(
    dplyr::desc(abs_correlation),
    variable_1,
    variable_2
  )

high_cor_pairs <- cor_pairs |>
  dplyr::filter(
    !is.na(abs_correlation),
    abs_correlation >= HIGH_CORRELATION_CUTOFF
  )

# -----------------------------------------------------------------------
# 8. Indicator-level redundancy summary
# -----------------------------------------------------------------------

high_correlation_summary <- dplyr::bind_rows(
  high_cor_pairs |>
    dplyr::transmute(
      variable = variable_1,
      correlated_with = variable_2,
      correlation = correlation,
      abs_correlation = abs_correlation
    ),
  high_cor_pairs |>
    dplyr::transmute(
      variable = variable_2,
      correlated_with = variable_1,
      correlation = correlation,
      abs_correlation = abs_correlation
    )
) |>
  dplyr::group_by(variable) |>
  dplyr::summarise(
    high_correlation_count = dplyr::n(),
    maximum_absolute_correlation = max(
      abs_correlation,
      na.rm = TRUE
    ),
    highly_correlated_with = paste(
      correlated_with[
        order(abs_correlation, decreasing = TRUE)
      ],
      collapse = "; "
    ),
    .groups = "drop"
  )

# Ensure indicators without high correlations remain in the summary
high_correlation_summary <- tibble::tibble(
  variable = indicator_vars
) |>
  dplyr::left_join(
    high_correlation_summary,
    by = "variable"
  ) |>
  dplyr::mutate(
    high_correlation_count = tidyr::replace_na(
      high_correlation_count,
      0L
    ),
    maximum_absolute_correlation = dplyr::if_else(
      high_correlation_count == 0L,
      NA_real_,
      maximum_absolute_correlation
    ),
    highly_correlated_with = tidyr::replace_na(
      highly_correlated_with,
      ""
    )
  )

# -----------------------------------------------------------------------
# 9. Consolidated statistical assessment
# -----------------------------------------------------------------------

statistical_assessment <- missingness_table |>
  dplyr::select(
    variable,
    observed_n,
    missing_n,
    missing_percent
  ) |>
  dplyr::left_join(
    variance_table |>
      dplyr::select(
        variable,
        unique_n,
        unique_percent,
        minimum,
        maximum,
        range,
        mean,
        median,
        variance,
        sd,
        zero_variance,
        near_zero_variance
      ),
    by = "variable"
  ) |>
  dplyr::left_join(
    high_correlation_summary,
    by = "variable"
  ) |>
  dplyr::mutate(
    variability_status = dplyr::case_when(
      zero_variance ~ "Zero variance",
      near_zero_variance ~ "Near-zero variance",
      TRUE ~ "Adequate variability"
    ),
    redundancy_status = dplyr::case_when(
      high_correlation_count == 0L ~ "No high-correlation flag",
      high_correlation_count == 1L ~ "Correlated with one indicator",
      high_correlation_count > 1L ~ "Correlated with multiple indicators",
      TRUE ~ NA_character_
    )
  ) |>
  dplyr::arrange(variable)

# -----------------------------------------------------------------------
# 10. Create manual retention-decision template
# -----------------------------------------------------------------------

# Attempt to obtain domains and descriptions from the Metadata sheet if
# those objects were created by the import script. The script continues
# safely if metadata are unavailable or use different column names.

retention_decisions <- statistical_assessment |>
  dplyr::transmute(
    variable,
    domain = "",
    indicator_description = "",
    missing_n,
    missing_percent,
    sd,
    variability_status,
    high_correlation_count,
    maximum_absolute_correlation,
    highly_correlated_with,
    conceptual_overlap = "",
    proposed_decision = "",
    statistical_reason = dplyr::case_when(
      zero_variance ~
        "Review for exclusion because the indicator has zero variance.",
      near_zero_variance ~
        "Review for exclusion because the indicator has near-zero variance.",
      high_correlation_count > 0L ~
        paste0(
          "Review potential redundancy with: ",
          highly_correlated_with,
          "."
        ),
      TRUE ~
        "No statistical exclusion flag identified."
    ),
    substantive_reason = "",
    final_decision = "",
    decision_notes = ""
  )

# Optional automatic addition of metadata fields
if (exists("nfhs_metadata", inherits = TRUE)) {

  metadata_names <- names(nfhs_metadata)

  metadata_variable_column <- intersect(
    metadata_names,
    c(
      "variable",
      "Variable",
      "variable_name",
      "Variable_Name",
      "r_variable"
    )
  )

  metadata_domain_column <- intersect(
    metadata_names,
    c(
      "domain",
      "Domain",
      "indicator_domain",
      "Indicator_Domain"
    )
  )

  metadata_description_column <- intersect(
    metadata_names,
    c(
      "description",
      "Description",
      "indicator",
      "Indicator",
      "indicator_description",
      "Indicator_Description"
    )
  )

  if (length(metadata_variable_column) > 0L) {

    metadata_for_join <- nfhs_metadata |>
      dplyr::rename(
        variable = dplyr::all_of(metadata_variable_column[1])
      ) |>
      dplyr::mutate(
        variable = as.character(variable)
      )

    if (length(metadata_domain_column) > 0L) {
      metadata_for_join <- metadata_for_join |>
        dplyr::rename(
          metadata_domain = dplyr::all_of(metadata_domain_column[1])
        )
    } else {
      metadata_for_join$metadata_domain <- ""
    }

    if (length(metadata_description_column) > 0L) {
      metadata_for_join <- metadata_for_join |>
        dplyr::rename(
          metadata_description =
            dplyr::all_of(metadata_description_column[1])
        )
    } else {
      metadata_for_join$metadata_description <- ""
    }

    metadata_for_join <- metadata_for_join |>
      dplyr::select(
        variable,
        metadata_domain,
        metadata_description
      ) |>
      dplyr::distinct(variable, .keep_all = TRUE)

    retention_decisions <- retention_decisions |>
      dplyr::left_join(
        metadata_for_join,
        by = "variable"
      ) |>
      dplyr::mutate(
        domain = dplyr::if_else(
          !is.na(metadata_domain) & metadata_domain != "",
          as.character(metadata_domain),
          domain
        ),
        indicator_description = dplyr::if_else(
          !is.na(metadata_description) &
            metadata_description != "",
          as.character(metadata_description),
          indicator_description
        )
      ) |>
      dplyr::select(
        -metadata_domain,
        -metadata_description
      )
  }
}

# -----------------------------------------------------------------------
# 11. Correlation heatmap
# -----------------------------------------------------------------------

heatmap_file <- here::here(
  "outputs",
  "figures",
  "correlation_heatmap.png"
)

grDevices::png(
  filename = heatmap_file,
  width = 3600,
  height = 3200,
  res = 300
)

corrplot::corrplot(
  cor_matrix,
  method = "color",
  type = "upper",
  order = "hclust",
  tl.cex = 0.65,
  tl.col = "black",
  tl.srt = 45,
  diag = FALSE,
  addCoef.col = NULL,
  mar = c(0, 0, 2, 0),
  title = paste0(
    "Correlation matrix of NFHS-6 indicators",
    "\nHigh-correlation threshold: |r| ≥ ",
    HIGH_CORRELATION_CUTOFF
  )
)

grDevices::dev.off()

# -----------------------------------------------------------------------
# 12. Plot strongest correlation pairs
# -----------------------------------------------------------------------

top_correlation_pairs <- cor_pairs |>
  dplyr::filter(!is.na(abs_correlation)) |>
  dplyr::slice_head(n = min(20L, nrow(cor_pairs))) |>
  dplyr::mutate(
    pair = paste(variable_1, variable_2, sep = "  —  "),
    pair = forcats::fct_reorder(pair, abs_correlation)
  )

if (nrow(top_correlation_pairs) > 0L) {

  strongest_correlations_plot <- ggplot2::ggplot(
    top_correlation_pairs,
    ggplot2::aes(
      x = abs_correlation,
      y = pair
    )
  ) +
    ggplot2::geom_col() +
    ggplot2::geom_vline(
      xintercept = HIGH_CORRELATION_CUTOFF,
      linetype = "dashed",
      linewidth = 0.6
    ) +
    ggplot2::scale_x_continuous(
      limits = c(0, 1),
      breaks = seq(0, 1, by = 0.2)
    ) +
    ggplot2::labs(
      title = "Strongest pairwise correlations among NFHS-6 indicators",
      subtitle = paste0(
        "Dashed line indicates |r| = ",
        HIGH_CORRELATION_CUTOFF
      ),
      x = "Absolute Pearson correlation",
      y = NULL
    ) +
    ggplot2::theme(
      plot.title.position = "plot",
      axis.text.y = ggplot2::element_text(size = 8)
    )

  ggplot2::ggsave(
    filename = here::here(
      "outputs",
      "figures",
      "strongest_correlation_pairs.png"
    ),
    plot = strongest_correlations_plot,
    width = 10,
    height = 8,
    units = "in",
    dpi = 300
  )
}

# -----------------------------------------------------------------------
# 13. Export tables
# -----------------------------------------------------------------------

readr::write_csv(
  missingness_table,
  here::here(
    "outputs",
    "tables",
    "variable_missingness_assessment.csv"
  )
)

readr::write_csv(
  variance_table,
  here::here(
    "outputs",
    "tables",
    "variance_assessment.csv"
  )
)

readr::write_csv(
  statistical_assessment,
  here::here(
    "outputs",
    "tables",
    "variable_statistical_assessment.csv"
  )
)

readr::write_csv(
  cor_pairs,
  here::here(
    "outputs",
    "supplementary",
    "all_correlation_pairs.csv"
  )
)

readr::write_csv(
  high_cor_pairs,
  here::here(
    "outputs",
    "tables",
    "high_correlation_pairs.csv"
  )
)

readr::write_csv(
  high_correlation_summary,
  here::here(
    "outputs",
    "tables",
    "indicator_redundancy_summary.csv"
  )
)

readr::write_csv(
  retention_decisions,
  here::here(
    "outputs",
    "tables",
    "variable_retention_decisions.csv"
  )
)

utils::write.csv(
  cor_matrix,
  here::here(
    "outputs",
    "supplementary",
    "correlation_matrix.csv"
  ),
  row.names = TRUE
)

utils::write.csv(
  pairwise_n_matrix,
  here::here(
    "outputs",
    "supplementary",
    "correlation_pairwise_sample_sizes.csv"
  ),
  row.names = TRUE
)

# -----------------------------------------------------------------------
# 14. Create text summary
# -----------------------------------------------------------------------

assessment_summary <- c(
  "NFHS-6 VARIABLE ASSESSMENT SUMMARY",
  "==================================",
  "",
  paste("Date:", Sys.Date()),
  paste("Total geographic units:", n_total_units),
  paste("Complete geographic units:", n_complete_units),
  paste("Units excluded by complete-case analysis:", n_excluded_units),
  paste("Number of candidate indicators:", length(indicator_vars)),
  paste(
    "High-correlation threshold:",
    HIGH_CORRELATION_CUTOFF
  ),
  paste(
    "Indicators with zero variance:",
    sum(variance_table$zero_variance, na.rm = TRUE)
  ),
  paste(
    "Indicators with near-zero variance:",
    sum(variance_table$near_zero_variance, na.rm = TRUE)
  ),
  paste(
    "High-correlation pairs:",
    nrow(high_cor_pairs)
  ),
  "",
  "IMPORTANT INTERPRETATION NOTE",
  "-----------------------------",
  paste(
    "No indicator has been excluded automatically.",
    "The variable_retention_decisions.csv file must be reviewed",
    "using both statistical evidence and substantive public-health",
    "relevance before PCA."
  )
)

readr::write_lines(
  assessment_summary,
  here::here(
    "outputs",
    "tables",
    "variable_assessment_summary.txt"
  )
)

# -----------------------------------------------------------------------
# 15. Save assessment object for downstream scripts
# -----------------------------------------------------------------------

variable_assessment_object <- list(
  assessment_date = Sys.Date(),
  high_correlation_cutoff = HIGH_CORRELATION_CUTOFF,
  candidate_indicators = indicator_vars,
  all_data = analysis_all,
  complete_data = analysis_complete,
  complete_states = analysis_complete$State,
  missingness_table = missingness_table,
  variance_table = variance_table,
  statistical_assessment = statistical_assessment,
  correlation_matrix = cor_matrix,
  pairwise_n_matrix = pairwise_n_matrix,
  correlation_pairs = cor_pairs,
  high_cor_pairs = high_cor_pairs,
  high_correlation_summary = high_correlation_summary,
  retention_decision_template = retention_decisions,
  retained_variables = NULL,
  excluded_variables = NULL,
  retention_decisions_finalized = FALSE
)

saveRDS(
  variable_assessment_object,
  here::here(
    "data",
    "processed",
    "variable_assessment.rds"
  )
)

# -----------------------------------------------------------------------
# 16. Completion message
# -----------------------------------------------------------------------

message("Variable assessment complete.")
message(
  "Review: outputs/tables/high_correlation_pairs.csv"
)
message(
  "Complete manually: ",
  "outputs/tables/variable_retention_decisions.csv"
)
message(
  "Do not proceed to PCA until final retention decisions have been recorded."
)
