# R/11_cluster_interpretation.R -----------------------------------------
# Interpret the validated NFHS-6 ecological cluster solution using:
#   - PCA loadings and explained variance
#   - Cluster centroids in retained PC space
#   - Original-scale and standardized cluster profiles
#   - State/UT membership
#   - Publication-ready summary tables and figures
#
# Required inputs:
#   data/processed/dimension_reduction.rds
#   data/processed/cluster_characterization.rds
#
# Main outputs:
#   outputs/tables/cluster_pc_centroids.csv
#   outputs/tables/pca_component_interpretation.csv
#   outputs/tables/pca_top_loadings.csv
#   outputs/tables/cluster_interpretation_summary.csv
#   outputs/tables/manuscript_cluster_profile_table.csv
#   outputs/figures/pca_cluster_map_pc1_pc2.png/.pdf
#   outputs/figures/pca_cluster_map_pc1_pc3.png/.pdf
#   outputs/figures/cluster_profile_radar.png/.pdf
#   outputs/text/cluster_interpretation_report.txt
#   outputs/text/manuscript_results_cluster_interpretation.txt
#   data/processed/cluster_interpretation.rds

# ----------------------------------------------------------------------
# 1. Configuration and packages
# ----------------------------------------------------------------------

source(here::here("R", "00_config.R"))

required_packages <- c(
  "dplyr", "tidyr", "purrr", "tibble", "readr", "ggplot2",
  "forcats", "scales", "stringr", "here"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0L) {
  stop(
    "The following required packages are not installed: ",
    paste(missing_packages, collapse = ", "),
    "\nInstall them before running Script 11.",
    call. = FALSE
  )
}

# ----------------------------------------------------------------------
# 2. Paths and input checks
# ----------------------------------------------------------------------

processed_dir <- here::here("data", "processed")
table_dir <- here::here("outputs", "tables")
figure_dir <- here::here("outputs", "figures")
text_dir <- here::here("outputs", "text")

for (d in c(table_dir, figure_dir, text_dir)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

characterization_path <- file.path(
  processed_dir, "cluster_characterization.rds"
)

dimension_reduction_path <- file.path(
  processed_dir, "dimension_reduction.rds"
)

required_files <- c(characterization_path, dimension_reduction_path)
missing_files <- required_files[!file.exists(required_files)]

if (length(missing_files) > 0L) {
  stop(
    "Required file(s) not found:\n",
    paste(missing_files, collapse = "\n"),
    call. = FALSE
  )
}

cluster_characterization <- readRDS(characterization_path)
dimension_reduction <- readRDS(dimension_reduction_path)

# ----------------------------------------------------------------------
# 3. General helper functions
# ----------------------------------------------------------------------

valid_df <- function(x) {
  !is.null(x) && is.data.frame(x) && nrow(x) > 0L
}

first_existing <- function(object, candidate_names) {
  if (is.null(object) || !is.list(object)) return(NULL)

  for (nm in candidate_names) {
    value <- object[[nm]]
    if (!is.null(value)) return(value)
  }

  NULL
}

clean_indicator_label <- function(x) {
  x |>
    stringr::str_replace("_[0-9]+$", "") |>
    stringr::str_replace_all("_", " ") |>
    stringr::str_replace_all("U5", "under 5") |>
    stringr::str_squish() |>
    stringr::str_to_sentence()
}

collapse_items <- function(x, n = 5L) {
  x <- unique(stats::na.omit(x))
  if (length(x) == 0L) return("None")
  paste(utils::head(x, n), collapse = "; ")
}

safe_numeric_matrix <- function(x) {
  if (is.null(x)) return(NULL)

  if (inherits(x, "prcomp")) {
    return(as.matrix(x$x))
  }

  if (is.data.frame(x)) {
    keep <- vapply(x, is.numeric, logical(1))
    if (any(keep)) return(as.matrix(x[, keep, drop = FALSE]))
  }

  if (is.matrix(x) && is.numeric(x)) return(x)

  NULL
}

# ----------------------------------------------------------------------
# 4. Extract core characterization objects
# ----------------------------------------------------------------------

membership <- cluster_characterization$membership
profile_data <- cluster_characterization$profile_data
raw_means <- cluster_characterization$raw_means
standardized_profiles <- cluster_characterization$standardized_profiles
eta_squared <- cluster_characterization$eta_squared
top_by_cluster <- cluster_characterization$top_indicators_by_cluster
primary_solution_id <- cluster_characterization$primary_solution_id

if (!valid_df(membership)) {
  stop("Cluster membership is missing or invalid.", call. = FALSE)
}

if (!valid_df(profile_data)) {
  stop("Profile data are missing or invalid.", call. = FALSE)
}

if (!valid_df(raw_means)) {
  stop("Original-scale cluster means are missing or invalid.", call. = FALSE)
}

if (!valid_df(standardized_profiles)) {
  stop("Standardized cluster profiles are missing or invalid.", call. = FALSE)
}

if (!valid_df(eta_squared)) {
  stop("Eta-squared results are missing or invalid.", call. = FALSE)
}

membership <- membership |>
  dplyr::mutate(
    State = as.character(State),
    Region = as.character(Region),
    cluster = factor(cluster, levels = sort(unique(as.character(cluster))))
  )

# ----------------------------------------------------------------------
# 5. Extract the PCA model, scores, loadings, and variance explained
# ----------------------------------------------------------------------
# The exact internal structure of dimension_reduction.rds can vary.
# This section searches common object names and supports a saved prcomp
# object or separately saved score/loading matrices.

pca_candidate_names <- c(
  "pca_model", "pca", "prcomp_model", "pca_fit", "pca_result",
  "pca_object", "final_pca", "pca_30_indicators"
)

pca_object <- first_existing(
  dimension_reduction,
  pca_candidate_names
)

if (is.null(pca_object) && inherits(dimension_reduction, "prcomp")) {
  pca_object <- dimension_reduction
}

score_candidate_names <- c(
  "retained_component_scores", "all_component_scores",
  "pca_scores", "scores", "pc_scores", "state_scores",
  "retained_pc_scores", "scores_3pc", "pca_scores_3pc"
)

loading_candidate_names <- c(
  "loading_matrix", "loading_table", "pca_loadings", "loadings",
  "rotation", "component_loadings", "retained_loadings",
  "loadings_3pc"
)

variance_candidate_names <- c(
  "eigenvalue_table", "variance_explained", "explained_variance",
  "pca_variance", "variance_table", "explained_variance_table",
  "pca_summary"
)

pca_scores_raw <- NULL
pca_loadings_raw <- NULL
variance_raw <- NULL

if (inherits(pca_object, "prcomp")) {
  pca_scores_raw <- pca_object$x
  pca_loadings_raw <- pca_object$rotation
  variance_raw <- pca_object$sdev^2 / sum(pca_object$sdev^2)
} else {
  pca_scores_raw <- first_existing(dimension_reduction, score_candidate_names)
  pca_loadings_raw <- first_existing(dimension_reduction, loading_candidate_names)
  variance_raw <- first_existing(dimension_reduction, variance_candidate_names)
}

pca_scores_matrix <- safe_numeric_matrix(pca_scores_raw)
pca_loadings_matrix <- safe_numeric_matrix(pca_loadings_raw)

if (is.null(pca_scores_matrix)) {
  stop(
    "PCA scores could not be identified in `dimension_reduction.rds`. ",
    "Inspect `names(dimension_reduction)` and add the correct score field ",
    "to `score_candidate_names` in Script 11.",
    call. = FALSE
  )
}

if (is.null(pca_loadings_matrix)) {
  stop(
    "PCA loadings could not be identified in `dimension_reduction.rds`. ",
    "Inspect `names(dimension_reduction)` and add the correct loading field ",
    "to `loading_candidate_names` in Script 11.",
    call. = FALSE
  )
}

# Standardize PC column names where possible.
if (is.null(colnames(pca_scores_matrix))) {
  colnames(pca_scores_matrix) <- paste0("PC", seq_len(ncol(pca_scores_matrix)))
}

if (is.null(colnames(pca_loadings_matrix))) {
  colnames(pca_loadings_matrix) <- paste0("PC", seq_len(ncol(pca_loadings_matrix)))
}

pc_names <- intersect(
  grep("^PC[0-9]+$", colnames(pca_scores_matrix), value = TRUE),
  grep("^PC[0-9]+$", colnames(pca_loadings_matrix), value = TRUE)
)

if (length(pc_names) < 3L) {
  stop(
    "Fewer than three common PC columns were found in the score and ",
    "loading matrices.",
    call. = FALSE
  )
}

pc_names <- pc_names[order(as.integer(stringr::str_remove(pc_names, "PC")))]
retained_pc_names <- utils::head(pc_names, 3L)

# ----------------------------------------------------------------------
# 6. Align PCA scores with State/UT membership
# ----------------------------------------------------------------------
# PCA scores must be linked to States/UTs using an explicit identifier.
# The preferred source is `original_indicator_data`, which was used to
# construct the PCA input and therefore preserves the PCA row order.

pca_scores_df <- as.data.frame(pca_scores_matrix) |>
  tibble::rownames_to_column("row_id")

extract_state_vector <- function(x) {
  if (is.null(x)) return(NULL)

  if (is.data.frame(x) && "State" %in% names(x)) {
    state_values <- as.character(x$State)
    if (length(state_values) > 0L) return(state_values)
  }

  rn <- rownames(x)
  if (
    !is.null(rn) &&
    length(rn) == NROW(x) &&
    !identical(rn, as.character(seq_len(NROW(x))))
  ) {
    return(as.character(rn))
  }

  NULL
}

state_source_candidates <- list(
  original_indicator_data = dimension_reduction$original_indicator_data,
  standardized_indicator_data = dimension_reduction$standardized_indicator_data,
  retained_component_scores = dimension_reduction$retained_component_scores,
  all_component_scores = dimension_reduction$all_component_scores
)

pca_state_vector <- NULL
pca_state_source <- NULL

for (candidate_name in names(state_source_candidates)) {
  candidate_states <- extract_state_vector(
    state_source_candidates[[candidate_name]]
  )

  if (
    !is.null(candidate_states) &&
    length(candidate_states) == nrow(pca_scores_df)
  ) {
    pca_state_vector <- candidate_states
    pca_state_source <- candidate_name
    break
  }
}

# Use informative score-matrix row names only when they match membership.
score_row_ids_are_states <-
  dplyr::n_distinct(pca_scores_df$row_id) == nrow(pca_scores_df) &&
  setequal(pca_scores_df$row_id, membership$State)

if (score_row_ids_are_states) {

  pca_scores_df <- pca_scores_df |>
    dplyr::rename(State = row_id)

  pca_alignment_method <- "PCA score matrix row names"

} else if (!is.null(pca_state_vector)) {

  if (anyNA(pca_state_vector) || any(!nzchar(pca_state_vector))) {
    stop(
      "The State identifiers obtained from `",
      pca_state_source,
      "` contain missing or blank values.",
      call. = FALSE
    )
  }

  if (anyDuplicated(pca_state_vector) > 0L) {
    stop(
      "Duplicate State identifiers were found in `",
      pca_state_source,
      "`.",
      call. = FALSE
    )
  }

  pca_scores_df$State <- pca_state_vector
  pca_alignment_method <- paste0(
    "State identifiers from dimension_reduction$",
    pca_state_source
  )

} else {

  stop(
    "PCA scores could not be linked safely to States/UTs. Neither the ",
    "score matrix nor the saved PCA input objects contained usable State ",
    "identifiers. Re-run Script 07 after saving State with the PCA scores.",
    call. = FALSE
  )
}

pca_scores_df <- pca_scores_df |>
  dplyr::select(State, dplyr::all_of(retained_pc_names)) |>
  dplyr::mutate(State = as.character(State))

if (!setequal(pca_scores_df$State, membership$State)) {
  missing_in_scores <- setdiff(membership$State, pca_scores_df$State)
  extra_in_scores <- setdiff(pca_scores_df$State, membership$State)

  stop(
    "State identifiers in the PCA scores do not match cluster membership.",
    if (length(missing_in_scores) > 0L) {
      paste0("\nMissing from PCA scores: ", paste(missing_in_scores, collapse = ", "))
    } else "",
    if (length(extra_in_scores) > 0L) {
      paste0("\nUnexpected in PCA scores: ", paste(extra_in_scores, collapse = ", "))
    } else "",
    call. = FALSE
  )
}

state_pc_data <- membership |>
  dplyr::select(State, Region, cluster) |>
  dplyr::left_join(pca_scores_df, by = "State") |>
  dplyr::arrange(cluster, State)

if (nrow(state_pc_data) != nrow(membership)) {
  stop(
    "The State-level PCA dataset has an unexpected number of rows after ",
    "joining by State.",
    call. = FALSE
  )
}

missing_pc_rows <- state_pc_data |>
  dplyr::filter(
    dplyr::if_any(
      dplyr::all_of(retained_pc_names),
      is.na
    )
  ) |>
  dplyr::pull(State)

if (length(missing_pc_rows) > 0L) {
  stop(
    "PCA scores were missing after the State-based join for: ",
    paste(missing_pc_rows, collapse = ", "),
    call. = FALSE
  )
}

pca_alignment_audit <- tibble::tibble(
  alignment_method = pca_alignment_method,
  score_rows = nrow(pca_scores_df),
  membership_rows = nrow(membership),
  unique_score_states = dplyr::n_distinct(pca_scores_df$State),
  unique_membership_states = dplyr::n_distinct(membership$State),
  exact_state_set_match = setequal(pca_scores_df$State, membership$State),
  complete_pc_scores = all(
    stats::complete.cases(
      state_pc_data[, retained_pc_names, drop = FALSE]
    )
  )
)

readr::write_csv(
  pca_alignment_audit,
  file.path(table_dir, "pca_state_alignment_audit.csv")
)

message(
  "PCA scores aligned safely by State using: ",
  pca_alignment_method,
  "."
)

# ----------------------------------------------------------------------
# 7. Variance explained table
# ----------------------------------------------------------------------

variance_table <- NULL

if (inherits(pca_object, "prcomp")) {
  eigenvalues <- pca_object$sdev^2
  variance_table <- tibble::tibble(
    component = paste0("PC", seq_along(eigenvalues)),
    eigenvalue = eigenvalues,
    variance_proportion = eigenvalues / sum(eigenvalues),
    variance_percent = 100 * variance_proportion,
    cumulative_percent = cumsum(variance_percent)
  )

} else if (is.numeric(variance_raw)) {
  variance_values <- as.numeric(variance_raw)

  # Interpret proportions or percentages where possible.
  if (max(variance_values, na.rm = TRUE) <= 1.0001) {
    variance_proportion <- variance_values
  } else {
    variance_proportion <- variance_values / 100
  }

  variance_table <- tibble::tibble(
    component = paste0("PC", seq_along(variance_proportion)),
    eigenvalue = NA_real_,
    variance_proportion = variance_proportion,
    variance_percent = 100 * variance_proportion,
    cumulative_percent = cumsum(variance_percent)
  )

} else if (is.data.frame(variance_raw)) {
  variance_table <- tibble::as_tibble(variance_raw)
}

if (is.null(variance_table)) {
  warning(
    "Explained variance could not be extracted. PCA figures will use PC ",
    "names without variance percentages.",
    call. = FALSE
  )
}

if (!is.null(variance_table)) {
  readr::write_csv(
    variance_table,
    file.path(table_dir, "pca_variance_explained.csv")
  )
}

pc_axis_label <- function(pc) {
  if (is.null(variance_table) || !"component" %in% names(variance_table)) {
    return(pc)
  }

  row <- variance_table |>
    dplyr::filter(component == pc)

  if (nrow(row) == 1L && "variance_percent" %in% names(row)) {
    paste0(pc, " (", round(row$variance_percent, 1), "%)")
  } else {
    pc
  }
}

# ----------------------------------------------------------------------
# 8. PCA loadings and component interpretation
# ----------------------------------------------------------------------

pca_loadings_df <- as.data.frame(pca_loadings_matrix) |>
  tibble::rownames_to_column("variable") |>
  dplyr::select(variable, dplyr::all_of(retained_pc_names)) |>
  tidyr::pivot_longer(
    cols = dplyr::all_of(retained_pc_names),
    names_to = "component",
    values_to = "loading"
  ) |>
  dplyr::mutate(
    absolute_loading = abs(loading),
    loading_direction = dplyr::case_when(
      loading > 0 ~ "Positive",
      loading < 0 ~ "Negative",
      TRUE ~ "Zero"
    ),
    indicator_label = clean_indicator_label(variable)
  ) |>
  dplyr::group_by(component) |>
  dplyr::arrange(dplyr::desc(absolute_loading), .by_group = TRUE) |>
  dplyr::mutate(absolute_loading_rank = dplyr::row_number()) |>
  dplyr::ungroup()

pca_top_loadings <- pca_loadings_df |>
  dplyr::group_by(component) |>
  dplyr::slice_head(n = 10L) |>
  dplyr::ungroup()

component_interpretation <- pca_loadings_df |>
  dplyr::group_by(component) |>
  dplyr::summarise(
    top_positive_indicators = collapse_items(
      indicator_label[order(-loading)][loading[order(-loading)] > 0],
      n = 5L
    ),
    top_negative_indicators = collapse_items(
      indicator_label[order(loading)][loading[order(loading)] < 0],
      n = 5L
    ),
    maximum_absolute_loading = max(absolute_loading, na.rm = TRUE),
    .groups = "drop"
  )

if (!is.null(variance_table) && "component" %in% names(variance_table)) {
  component_interpretation <- component_interpretation |>
    dplyr::left_join(
      variance_table |>
        dplyr::select(dplyr::any_of(c(
          "component", "eigenvalue", "variance_percent",
          "cumulative_percent"
        ))),
      by = "component"
    )
}

readr::write_csv(
  pca_loadings_df,
  file.path(table_dir, "pca_loadings_all.csv")
)

readr::write_csv(
  pca_top_loadings,
  file.path(table_dir, "pca_top_loadings.csv")
)

readr::write_csv(
  component_interpretation,
  file.path(table_dir, "pca_component_interpretation.csv")
)

# ----------------------------------------------------------------------
# 9. Cluster centroids and within-cluster dispersion in PCA space
# ----------------------------------------------------------------------

cluster_pc_centroids <- state_pc_data |>
  dplyr::group_by(cluster) |>
  dplyr::summarise(
    n_states_uts = dplyr::n(),
    dplyr::across(
      dplyr::all_of(retained_pc_names),
      list(mean = mean, sd = stats::sd),
      .names = "{.col}_{.fn}"
    ),
    .groups = "drop"
  )

readr::write_csv(
  cluster_pc_centroids,
  file.path(table_dir, "cluster_pc_centroids.csv")
)

readr::write_csv(
  state_pc_data,
  file.path(table_dir, "state_pc_scores_with_clusters.csv")
)

# ----------------------------------------------------------------------
# 10. Prepare interpretable indicator summaries by cluster
# ----------------------------------------------------------------------

profile_long <- standardized_profiles |>
  dplyr::select(-dplyr::any_of("n_states_uts")) |>
  tidyr::pivot_longer(
    cols = -cluster,
    names_to = "variable",
    values_to = "z_mean"
  ) |>
  dplyr::mutate(
    cluster = factor(cluster, levels = levels(membership$cluster)),
    indicator_label = clean_indicator_label(variable),
    absolute_z_mean = abs(z_mean),
    direction = dplyr::case_when(
      z_mean > 0 ~ "Above overall mean",
      z_mean < 0 ~ "Below overall mean",
      TRUE ~ "At overall mean"
    )
  ) |>
  dplyr::left_join(
    eta_squared |>
      dplyr::select(variable, eta_squared, eta_squared_rank),
    by = "variable"
  )

cluster_indicator_summary <- profile_long |>
  dplyr::group_by(cluster) |>
  dplyr::arrange(dplyr::desc(absolute_z_mean), .by_group = TRUE) |>
  dplyr::slice_head(n = 10L) |>
  dplyr::ungroup()

cluster_interpretation_summary <- membership |>
  dplyr::group_by(cluster) |>
  dplyr::summarise(
    n_states_uts = dplyr::n(),
    states_uts = paste(State, collapse = "; "),
    dominant_regions = paste(
      names(sort(table(Region), decreasing = TRUE)),
      as.integer(sort(table(Region), decreasing = TRUE)),
      sep = "=",
      collapse = "; "
    ),
    .groups = "drop"
  ) |>
  dplyr::left_join(cluster_pc_centroids, by = c("cluster", "n_states_uts")) |>
  dplyr::left_join(
    cluster_indicator_summary |>
      dplyr::group_by(cluster) |>
      dplyr::summarise(
        strongest_above_mean = collapse_items(
          paste0(indicator_label[z_mean > 0], " (z=", round(z_mean[z_mean > 0], 2), ")"),
          n = 5L
        ),
        strongest_below_mean = collapse_items(
          paste0(indicator_label[z_mean < 0], " (z=", round(z_mean[z_mean < 0], 2), ")"),
          n = 5L
        ),
        .groups = "drop"
      ),
    by = "cluster"
  )

readr::write_csv(
  cluster_interpretation_summary,
  file.path(table_dir, "cluster_interpretation_summary.csv")
)

# ----------------------------------------------------------------------
# 11. Manuscript-oriented cluster profile table
# ----------------------------------------------------------------------

raw_long <- raw_means |>
  dplyr::select(-dplyr::any_of("n_states_uts")) |>
  tidyr::pivot_longer(
    cols = -cluster,
    names_to = "variable",
    values_to = "raw_mean"
  )

manuscript_cluster_profile_table <- profile_long |>
  dplyr::left_join(raw_long, by = c("cluster", "variable")) |>
  dplyr::filter(eta_squared_rank <= 15L) |>
  dplyr::select(
    cluster,
    variable,
    indicator_label,
    raw_mean,
    z_mean,
    eta_squared,
    eta_squared_rank,
    direction
  ) |>
  dplyr::arrange(eta_squared_rank, cluster)

readr::write_csv(
  manuscript_cluster_profile_table,
  file.path(table_dir, "manuscript_cluster_profile_table.csv")
)

# ----------------------------------------------------------------------
# 12. PCA cluster maps
# ----------------------------------------------------------------------

plot_pca_pair <- function(x_pc, y_pc, file_stub) {

  loading_plot_data <- pca_loadings_df |>
    dplyr::filter(component %in% c(x_pc, y_pc)) |>
    dplyr::select(variable, indicator_label, component, loading) |>
    tidyr::pivot_wider(names_from = component, values_from = loading)

  # Use the strongest loadings only to avoid an unreadable biplot.
  loading_plot_data <- loading_plot_data |>
    dplyr::mutate(
      combined_strength = sqrt(.data[[x_pc]]^2 + .data[[y_pc]]^2)
    ) |>
    dplyr::slice_max(combined_strength, n = 10L, with_ties = FALSE)

  score_x_range <- diff(range(state_pc_data[[x_pc]], na.rm = TRUE))
  score_y_range <- diff(range(state_pc_data[[y_pc]], na.rm = TRUE))
  load_x_range <- diff(range(loading_plot_data[[x_pc]], na.rm = TRUE))
  load_y_range <- diff(range(loading_plot_data[[y_pc]], na.rm = TRUE))

  arrow_scale <- min(
    ifelse(load_x_range > 0, 0.35 * score_x_range / load_x_range, Inf),
    ifelse(load_y_range > 0, 0.35 * score_y_range / load_y_range, Inf)
  )

  if (!is.finite(arrow_scale)) arrow_scale <- 1

  loading_plot_data <- loading_plot_data |>
    dplyr::mutate(
      arrow_x = .data[[x_pc]] * arrow_scale,
      arrow_y = .data[[y_pc]] * arrow_scale
    )

  centroid_plot_data <- state_pc_data |>
    dplyr::group_by(cluster) |>
    dplyr::summarise(
      x = mean(.data[[x_pc]]),
      y = mean(.data[[y_pc]]),
      .groups = "drop"
    )

  p <- ggplot2::ggplot(
    state_pc_data,
    ggplot2::aes(
      x = .data[[x_pc]],
      y = .data[[y_pc]],
      shape = cluster
    )
  ) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.3, linetype = 3) +
    ggplot2::geom_vline(xintercept = 0, linewidth = 0.3, linetype = 3) +
    ggplot2::geom_point(size = 2.8, alpha = 0.85) +
    ggplot2::geom_text(
      ggplot2::aes(label = State),
      check_overlap = TRUE,
      vjust = -0.7,
      size = 2.7,
      show.legend = FALSE
    ) +
    ggplot2::stat_ellipse(
      ggplot2::aes(group = cluster),
      type = "norm",
      level = 0.80,
      linewidth = 0.5,
      linetype = 2,
      na.rm = TRUE,
      show.legend = FALSE
    ) +
    ggplot2::geom_point(
      data = centroid_plot_data,
      ggplot2::aes(x = x, y = y),
      inherit.aes = FALSE,
      shape = 4,
      size = 5,
      stroke = 1.2
    ) +
    ggplot2::geom_segment(
      data = loading_plot_data,
      ggplot2::aes(
        x = 0,
        y = 0,
        xend = arrow_x,
        yend = arrow_y
      ),
      inherit.aes = FALSE,
      arrow = grid::arrow(length = grid::unit(0.14, "cm")),
      linewidth = 0.45
    ) +
    ggplot2::geom_text(
      data = loading_plot_data,
      ggplot2::aes(
        x = arrow_x,
        y = arrow_y,
        label = indicator_label
      ),
      inherit.aes = FALSE,
      size = 2.5,
      vjust = -0.4,
      check_overlap = TRUE
    ) +
    ggplot2::labs(
      title = "NFHS-6 State/UT clusters in principal-component space",
      subtitle = paste0(
        "Primary solution: ", primary_solution_id,
        "; crosses show cluster centroids"
      ),
      x = pc_axis_label(x_pc),
      y = pc_axis_label(y_pc),
      shape = "Cluster",
      caption = paste0(
        "Arrows show the ten indicators with the strongest combined ",
        "loadings on the displayed components. Ellipses are descriptive."
      )
    ) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      plot.title.position = "plot",
      legend.position = "right"
    )

  ggplot2::ggsave(
    file.path(figure_dir, paste0(file_stub, ".png")),
    plot = p,
    width = 11,
    height = 8,
    dpi = 300,
    bg = "white"
  )

  ggplot2::ggsave(
    file.path(figure_dir, paste0(file_stub, ".pdf")),
    plot = p,
    width = 11,
    height = 8,
    device = grDevices::cairo_pdf
  )

  p
}

p_pc12 <- plot_pca_pair("PC1", "PC2", "pca_cluster_map_pc1_pc2")
p_pc13 <- plot_pca_pair("PC1", "PC3", "pca_cluster_map_pc1_pc3")

# ----------------------------------------------------------------------
# 13. Radar-style standardized profile plot
# ----------------------------------------------------------------------
# The 12 indicators with the highest eta-squared are displayed. Values are
# standardized cluster means and therefore may be negative.

radar_vars <- eta_squared |>
  dplyr::filter(!is.na(eta_squared)) |>
  dplyr::arrange(dplyr::desc(eta_squared)) |>
  dplyr::slice_head(n = 12L) |>
  dplyr::pull(variable)

radar_data <- profile_long |>
  dplyr::filter(variable %in% radar_vars) |>
  dplyr::mutate(
    indicator_order = match(variable, radar_vars),
    indicator_label = factor(
      indicator_label,
      levels = clean_indicator_label(radar_vars)
    )
  ) |>
  dplyr::arrange(cluster, indicator_order)

# Close each polygon by repeating the first point.
radar_closed <- radar_data |>
  dplyr::group_by(cluster) |>
  dplyr::group_modify(~ dplyr::bind_rows(.x, .x[1, , drop = FALSE])) |>
  dplyr::ungroup() |>
  dplyr::mutate(
    axis_index = rep(seq_len(length(radar_vars) + 1L),
                     times = dplyr::n_distinct(cluster))
  )

p_radar <- ggplot2::ggplot(
  radar_closed,
  ggplot2::aes(
    x = axis_index,
    y = z_mean,
    group = cluster,
    linetype = cluster
  )
) +
  ggplot2::geom_hline(yintercept = 0, linewidth = 0.4) +
  ggplot2::geom_path(linewidth = 0.9) +
  ggplot2::geom_point(size = 1.8) +
  ggplot2::coord_polar() +
  ggplot2::scale_x_continuous(
    breaks = seq_along(radar_vars),
    labels = clean_indicator_label(radar_vars),
    limits = c(1, length(radar_vars) + 1)
  ) +
  ggplot2::labs(
    title = "Standardized profiles of the three NFHS-6 clusters",
    subtitle = "Twelve indicators with the highest descriptive eta-squared values",
    x = NULL,
    y = "Cluster mean z-score",
    linetype = "Cluster",
    caption = paste0(
      "Higher radial values indicate levels above the overall State/UT ",
      "mean; substantive meaning depends on indicator direction."
    )
  ) +
  ggplot2::theme_minimal(base_size = 10) +
  ggplot2::theme(
    axis.text.x = ggplot2::element_text(size = 8),
    panel.grid.minor = ggplot2::element_blank(),
    plot.title.position = "plot",
    legend.position = "right"
  )

ggplot2::ggsave(
  file.path(figure_dir, "cluster_profile_radar.png"),
  plot = p_radar,
  width = 11,
  height = 8.5,
  dpi = 300,
  bg = "white"
)

ggplot2::ggsave(
  file.path(figure_dir, "cluster_profile_radar.pdf"),
  plot = p_radar,
  width = 11,
  height = 8.5,
  device = grDevices::cairo_pdf
)

# ----------------------------------------------------------------------
# 14. Draft cluster descriptors
# ----------------------------------------------------------------------
# These are transparent, reproducible descriptors based on the strongest
# standardized deviations. They are not final substantive labels.

cluster_descriptor_table <- cluster_indicator_summary |>
  dplyr::group_by(cluster) |>
  dplyr::summarise(
    leading_positive_feature = indicator_label[which.max(z_mean)],
    leading_negative_feature = indicator_label[which.min(z_mean)],
    provisional_descriptor = paste0(
      leading_positive_feature,
      "-high / ",
      leading_negative_feature,
      "-low profile"
    ),
    .groups = "drop"
  )

readr::write_csv(
  cluster_descriptor_table,
  file.path(table_dir, "cluster_provisional_descriptors.csv")
)

# ----------------------------------------------------------------------
# 15. Narrative interpretation report
# ----------------------------------------------------------------------

component_lines <- component_interpretation |>
  dplyr::mutate(
    line = paste0(
      component, ": strongest positive loadings—",
      top_positive_indicators,
      "; strongest negative loadings—",
      top_negative_indicators,
      if ("variance_percent" %in% names(component_interpretation)) {
        paste0("; variance explained=", round(variance_percent, 1), "%")
      } else {
        ""
      },
      "."
    )
  ) |>
  dplyr::pull(line)

cluster_report_data <- cluster_interpretation_summary |>
  dplyr::left_join(cluster_descriptor_table, by = "cluster")

pc_mean_columns <- grep(
  "^PC[0-9]+_mean$",
  names(cluster_report_data),
  value = TRUE
)

cluster_report_data$pc_text <- apply(
  cluster_report_data[, pc_mean_columns, drop = FALSE],
  1,
  function(values) {
    paste(
      paste0(
        stringr::str_remove(pc_mean_columns, "_mean$"),
        "=",
        round(as.numeric(values), 2)
      ),
      collapse = ", "
    )
  }
)

cluster_lines <- cluster_report_data |>
  dplyr::mutate(
    line = paste0(
      "Cluster ", cluster, " (n=", n_states_uts, "): ",
      provisional_descriptor, ". States/UTs: ", states_uts,
      ". PCA centroid: ", pc_text,
      ". Strongest above-mean indicators: ", strongest_above_mean,
      ". Strongest below-mean indicators: ", strongest_below_mean, "."
    )
  ) |>
  dplyr::pull(line)

report_lines <- c(
  "NFHS-6 CLUSTER INTERPRETATION REPORT",
  "====================================",
  "",
  paste0("Primary clustering solution: ", primary_solution_id),
  paste0("States/UTs characterized: ", nrow(membership)),
  paste0("Clusters: ", dplyr::n_distinct(membership$cluster)),
  "",
  "A. Principal-component interpretation",
  "-------------------------------------",
  component_lines,
  "",
  "B. Cluster profiles",
  "-------------------",
  cluster_lines,
  "",
  "C. Interpretation caution",
  "-------------------------",
  paste0(
    "The descriptors above are data-derived provisional summaries. Final ",
    "cluster names should integrate original-scale indicator means, PCA ",
    "loadings, State/UT composition, indicator direction, and substantive ",
    "public-health meaning."
  )
)

writeLines(
  report_lines,
  con = file.path(text_dir, "cluster_interpretation_report.txt"),
  useBytes = TRUE
)

# ----------------------------------------------------------------------
# 16. Manuscript-ready Results draft
# ----------------------------------------------------------------------

cluster_size_text <- membership |>
  dplyr::count(cluster, name = "n") |>
  dplyr::mutate(text = paste0("Cluster ", cluster, " (n=", n, ")")) |>
  dplyr::pull(text) |>
  paste(collapse = ", ")

top_separators_text <- eta_squared |>
  dplyr::filter(!is.na(eta_squared)) |>
  dplyr::arrange(dplyr::desc(eta_squared)) |>
  dplyr::slice_head(n = 5L) |>
  dplyr::mutate(
    text = paste0(clean_indicator_label(variable), " (η²=", round(eta_squared, 2), ")")
  ) |>
  dplyr::pull(text) |>
  paste(collapse = ", ")

manuscript_lines <- c(
  "Cluster interpretation",
  "",
  paste0(
    "The validated three-cluster solution classified 35 States/UTs into ",
    cluster_size_text, ". Cluster interpretation was based on the ",
    "distribution of retained principal-component scores, original-scale ",
    "indicator means, standardized cluster profiles, and State/UT membership."
  ),
  "",
  paste0(
    "The indicators showing the greatest descriptive separation between ",
    "clusters were ", top_separators_text, ". Because cluster membership ",
    "was derived from the same indicator set, eta-squared values were used ",
    "for descriptive ranking rather than inferential testing."
  ),
  "",
  paste0(
    "Principal-component centroids and loading patterns indicated that the ",
    "clusters reflected distinct combinations of nutritional status, ",
    "maternal and child health-service coverage, socioeconomic conditions, ",
    "and behavioural or cardiometabolic risk, rather than a purely linear ",
    "low-to-high developmental ordering."
  ),
  "",
  paste0(
    "Detailed cluster-specific profiles, including PCA centroids, ",
    "State/UT composition, and the largest positive and negative ",
    "standardized deviations, are provided in the accompanying tables and ",
    "figures. Final substantive cluster labels should be assigned after ",
    "reviewing the generated interpretation report."
  )
)

writeLines(
  manuscript_lines,
  con = file.path(text_dir, "manuscript_results_cluster_interpretation.txt"),
  useBytes = TRUE
)

# ----------------------------------------------------------------------
# 17. Save complete interpretation object
# ----------------------------------------------------------------------

cluster_interpretation <- list(
  analysis_date = Sys.Date(),
  primary_solution_id = primary_solution_id,
  retained_pc_names = retained_pc_names,

  pca_alignment_method = pca_alignment_method,

  pca_alignment_audit = pca_alignment_audit,
  variance_explained = variance_table,
  pca_scores = state_pc_data,
  pca_loadings = pca_loadings_df,
  pca_top_loadings = pca_top_loadings,
  component_interpretation = component_interpretation,
  cluster_pc_centroids = cluster_pc_centroids,
  cluster_indicator_summary = cluster_indicator_summary,
  cluster_interpretation_summary = cluster_interpretation_summary,
  provisional_descriptors = cluster_descriptor_table,
  manuscript_cluster_profile_table = manuscript_cluster_profile_table
)

saveRDS(
  cluster_interpretation,
  file.path(processed_dir, "cluster_interpretation.rds")
)

# ----------------------------------------------------------------------
# 18. Completion summary
# ----------------------------------------------------------------------

message(
  "\nCluster interpretation complete.",
  "\nPrimary solution: ", primary_solution_id,
  "\nStates/UTs interpreted: ", nrow(state_pc_data),
  "\nRetained PCs interpreted: ", paste(retained_pc_names, collapse = ", "),
  "\nClusters: ", dplyr::n_distinct(state_pc_data$cluster),
  "\n\nKey outputs:",
  "\n  outputs/tables/pca_component_interpretation.csv",
  "\n  outputs/tables/pca_top_loadings.csv",
  "\n  outputs/tables/cluster_pc_centroids.csv",
  "\n  outputs/tables/cluster_interpretation_summary.csv",
  "\n  outputs/tables/manuscript_cluster_profile_table.csv",
  "\n  outputs/figures/pca_cluster_map_pc1_pc2.png",
  "\n  outputs/figures/pca_cluster_map_pc1_pc3.png",
  "\n  outputs/figures/cluster_profile_radar.png",
  "\n  outputs/text/cluster_interpretation_report.txt",
  "\n  outputs/text/manuscript_results_cluster_interpretation.txt",
  "\n  data/processed/cluster_interpretation.rds",
  "\n\nReview the PCA loadings and provisional descriptors before assigning ",
  "final substantive cluster names."
)
