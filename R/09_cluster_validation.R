# R/09_cluster_validation.R --------------------------------------------
# Purpose:
# Validate the predefined NFHS-6 three-cluster solution using:
#   1. Bootstrap Jaccard stability
#   2. Agreement across clustering algorithms
#   3. Agreement across PCA/full-indicator representations
#   4. Pairwise Adjusted Rand Index (ARI)
#   5. State/UT membership consistency
#
# IMPORTANT:
# - Manual 80% subsampling has been removed because it is poorly suited
#   to only 36 ecological units, particularly when one cluster is small.
# - This script validates the explicitly defined primary candidate:
#       PCA_3PC / kmeans / k = 3
# - It reads completed solutions from cluster_analysis.rds and does not
#   rerun Script 08.

# ---------------------------------------------------------------------
# 1. Primary candidate to be validated
# ---------------------------------------------------------------------

TARGET_PRIMARY_REPRESENTATION <- "PCA_3PC"
TARGET_PRIMARY_METHOD <- "kmeans"
TARGET_PRIMARY_K <- 3L

VALIDATION_SEED <- 2026L
BOOTSTRAP_ITERATIONS <- 1000L
KMEANS_NSTART <- 100L
KMEANS_ITER_MAX <- 1000L

allowed_validation_methods <- c("kmeans", "pam", "ward_d2")

# ---------------------------------------------------------------------
# 2. Confirm required packages
# ---------------------------------------------------------------------

required_packages <- c(
  "here", "dplyr", "tidyr", "purrr", "readr", "tibble",
  "ggplot2", "forcats", "cluster", "fpc", "mclust", "clue"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0L) {
  stop(
    "Install the following packages before running this script: ",
    paste(missing_packages, collapse = ", ")
  )
}

# ---------------------------------------------------------------------
# 3. Load completed cluster-analysis object
# ---------------------------------------------------------------------

cluster_analysis_path <- here::here(
  "data", "processed", "cluster_analysis.rds"
)

if (!file.exists(cluster_analysis_path)) {
  stop(
    "Cluster-analysis object not found at: ",
    cluster_analysis_path,
    ". Run R/08_cluster_analysis.R first."
  )
}

cluster_analysis_object <- readRDS(cluster_analysis_path)

required_object_elements <- c(
  "representation_list",
  "cluster_solutions",
  "all_cluster_assignments",
  "cluster_metadata",
  "cluster_metrics",
  "cluster_metrics_ranked",
  "candidate_k"
)

missing_elements <- setdiff(
  required_object_elements,
  names(cluster_analysis_object)
)

if (length(missing_elements) > 0L) {
  stop(
    "cluster_analysis.rds is missing: ",
    paste(missing_elements, collapse = ", "),
    ". Re-run the revised Script 08."
  )
}

representation_list <- cluster_analysis_object$representation_list
cluster_solution_list <- cluster_analysis_object$cluster_solutions
all_cluster_assignments <- cluster_analysis_object$all_cluster_assignments
cluster_metadata <- cluster_analysis_object$cluster_metadata

# ---------------------------------------------------------------------
# 4. Validate primary-candidate specification
# ---------------------------------------------------------------------

if (!TARGET_PRIMARY_REPRESENTATION %in% names(representation_list)) {
  stop(
    "Target representation is unavailable: ",
    TARGET_PRIMARY_REPRESENTATION
  )
}

if (!TARGET_PRIMARY_METHOD %in% allowed_validation_methods) {
  stop(
    "TARGET_PRIMARY_METHOD must be one of: ",
    paste(allowed_validation_methods, collapse = ", ")
  )
}

if (!TARGET_PRIMARY_K %in% cluster_analysis_object$candidate_k) {
  stop("TARGET_PRIMARY_K was not evaluated in Script 08.")
}

primary_solution_id <- paste(
  TARGET_PRIMARY_REPRESENTATION,
  TARGET_PRIMARY_METHOD,
  paste0("k", TARGET_PRIMARY_K),
  sep = "__"
)

if (!primary_solution_id %in% names(cluster_solution_list)) {
  stop(
    "Target primary solution was not fitted successfully: ",
    primary_solution_id
  )
}

saved_primary_id <- cluster_analysis_object$predefined_primary_solution_id

if (
  !is.null(saved_primary_id) &&
  !identical(saved_primary_id, primary_solution_id)
) {
  warning(
    "The saved Script 08 metadata identify ",
    saved_primary_id,
    " as the predefined primary solution, but this validation script ",
    "is explicitly validating ",
    primary_solution_id,
    ". Update 00_config.R and rerun Script 08 before final publication."
  )
}

primary_representation_name <- TARGET_PRIMARY_REPRESENTATION
PRIMARY_CLUSTER_METHOD <- TARGET_PRIMARY_METHOD
PRIMARY_CLUSTER_K <- TARGET_PRIMARY_K

primary_representation <- as.matrix(
  representation_list[[primary_representation_name]]
)

storage.mode(primary_representation) <- "double"

if (anyNA(primary_representation) ||
    any(!is.finite(primary_representation))) {
  stop("Primary representation contains missing or non-finite values.")
}

primary_solution <- cluster_solution_list[[primary_solution_id]]
primary_clusters <- as.integer(primary_solution$clusters)
names(primary_clusters) <- names(primary_solution$clusters)

if (is.null(names(primary_clusters))) {
  names(primary_clusters) <- rownames(primary_representation)
}

if (!setequal(names(primary_clusters), rownames(primary_representation))) {
  stop("Primary cluster labels and representation row names do not match.")
}

primary_clusters <- primary_clusters[rownames(primary_representation)]
primary_state_order <- rownames(primary_representation)
n_units <- nrow(primary_representation)

if (dplyr::n_distinct(primary_clusters) != PRIMARY_CLUSTER_K) {
  stop("The primary solution does not contain the requested number of clusters.")
}

message(
  "Starting validation for ",
  primary_solution_id,
  " using ", n_units, " States/UTs."
)

# ---------------------------------------------------------------------
# 5. Create output directories
# ---------------------------------------------------------------------

output_directories <- c(
  here::here("outputs", "tables"),
  here::here("outputs", "figures"),
  here::here("outputs", "supplementary"),
  here::here("outputs", "clusters"),
  here::here("data", "processed")
)

purrr::walk(
  output_directories,
  dir.create,
  recursive = TRUE,
  showWarnings = FALSE
)

# ---------------------------------------------------------------------
# 6. Utility functions
# ---------------------------------------------------------------------

safe_mean <- function(x) {
  if (length(x) == 0L || all(is.na(x))) return(NA_real_)
  mean(x, na.rm = TRUE)
}

safe_min <- function(x) {
  if (length(x) == 0L || all(is.na(x))) return(NA_real_)
  min(x, na.rm = TRUE)
}

safe_max <- function(x) {
  if (length(x) == 0L || all(is.na(x))) return(NA_real_)
  max(x, na.rm = TRUE)
}

align_cluster_vector <- function(cluster_vector, state_order) {
  if (is.null(names(cluster_vector))) {
    stop("Cluster vector has no State/UT names.")
  }

  if (!all(state_order %in% names(cluster_vector))) {
    stop("Some States/UTs are absent from a cluster vector.")
  }

  as.integer(cluster_vector[state_order])
}

match_cluster_labels <- function(reference_clusters, candidate_clusters) {
  reference_clusters <- as.integer(reference_clusters)
  candidate_clusters <- as.integer(candidate_clusters)

  if (length(reference_clusters) != length(candidate_clusters)) {
    stop("Reference and candidate vectors have different lengths.")
  }

  if (anyNA(reference_clusters) || anyNA(candidate_clusters)) {
    stop("Missing cluster labels cannot be matched.")
  }

  reference_levels <- sort(unique(reference_clusters))
  candidate_levels <- sort(unique(candidate_clusters))

  overlap <- table(
    factor(candidate_clusters, levels = candidate_levels),
    factor(reference_clusters, levels = reference_levels)
  )

  n_candidate <- length(candidate_levels)
  n_reference <- length(reference_levels)
  n_square <- max(n_candidate, n_reference)

  padded_overlap <- matrix(0, nrow = n_square, ncol = n_square)
  padded_overlap[seq_len(n_candidate), seq_len(n_reference)] <- overlap

  assigned_columns <- as.integer(
    clue::solve_LSAP(padded_overlap, maximum = TRUE)
  )[seq_len(n_candidate)]

  mapped_reference <- rep(NA_integer_, n_candidate)
  real_matches <- assigned_columns <= n_reference
  mapped_reference[real_matches] <-
    reference_levels[assigned_columns[real_matches]]

  candidate_to_reference <- stats::setNames(
    mapped_reference,
    as.character(candidate_levels)
  )

  as.integer(
    unname(candidate_to_reference[as.character(candidate_clusters)])
  )
}

calculate_solution_agreement <- function(reference_clusters, candidate_clusters) {
  if (length(reference_clusters) != length(candidate_clusters)) {
    stop("Cluster vectors must have equal length.")
  }

  relabelled_candidate <- match_cluster_labels(
    reference_clusters,
    candidate_clusters
  )

  matched_observation <- !is.na(relabelled_candidate)
  exact_agreement <- mean(
    matched_observation & reference_clusters == relabelled_candidate
  )

  tibble::tibble(
    adjusted_rand_index = mclust::adjustedRandIndex(
      reference_clusters,
      candidate_clusters
    ),
    exact_membership_agreement = exact_agreement,
    exact_membership_agreement_percent = 100 * exact_agreement,
    reference_clusters_observed = dplyr::n_distinct(reference_clusters),
    candidate_clusters_observed = dplyr::n_distinct(candidate_clusters),
    equal_observed_cluster_count =
      dplyr::n_distinct(reference_clusters) ==
      dplyr::n_distinct(candidate_clusters),
    unmatched_observations_n = sum(!matched_observation)
  )
}

classify_jaccard <- function(x) {
  dplyr::case_when(
    is.na(x) ~ "Not available",
    x >= 0.85 ~ "Highly stable",
    x >= 0.75 ~ "Stable",
    x >= 0.60 ~ "Moderately stable",
    x >= 0.50 ~ "Weak stability",
    TRUE ~ "Unstable"
  )
}

run_kmeans_clusterboot <- function(data_matrix, seed) {

  set.seed(seed)

  fpc::clusterboot(
    data = as.matrix(data_matrix),
    B = BOOTSTRAP_ITERATIONS,
    bootmethod = "boot",
    bscompare = TRUE,
    multipleboot = FALSE,
    clustermethod = fpc::kmeansCBI,
    krange = PRIMARY_CLUSTER_K,
    runs = KMEANS_NSTART,
    iter.max = KMEANS_ITER_MAX,
    algorithm = "Hartigan-Wong",
    seed = seed,
    count = FALSE,
    showplots = FALSE
  )
}

align_bootstrap_statistics <- function(
    bootstrap_result,
    reference_clusters
) {

  reference_clusters <- as.integer(reference_clusters)
  bootstrap_clusters <- as.integer(bootstrap_result$partition)

  stopifnot(
    length(reference_clusters) == length(bootstrap_clusters),
    !anyNA(reference_clusters),
    !anyNA(bootstrap_clusters),
    setequal(bootstrap_clusters, seq_along(bootstrap_result$bootmean))
  )

  reference_ari <- mclust::adjustedRandIndex(
    reference_clusters,
    bootstrap_clusters
  )

  if (!isTRUE(all.equal(reference_ari, 1))) {
    stop(
      "Bootstrap reference partition differs from the saved solution. ARI = ",
      reference_ari
    )
  }

  overlap <- table(
    Primary = factor(reference_clusters),
    Bootstrap = factor(
      bootstrap_clusters,
      levels = seq_along(bootstrap_result$bootmean)
    )
  )

  mapped_clusters <- as.integer(
    rownames(overlap)[apply(overlap, 2, which.max)]
  )

  stopifnot(
    !anyDuplicated(mapped_clusters),
    setequal(mapped_clusters, unique(reference_clusters))
  )

  print(overlap)
  message("Bootstrap reference ARI: ", reference_ari)

  tibble::tibble(
    cluster = mapped_clusters,
    bootstrap_jaccard = as.numeric(bootstrap_result$bootmean),
    dissolved_count = as.integer(bootstrap_result$bootbrd),
    recovered_count = as.integer(bootstrap_result$bootrecover)
  ) |>
    dplyr::mutate(
      stability_interpretation =
        classify_jaccard(bootstrap_jaccard)
    ) |>
    dplyr::arrange(cluster)
}

# ---------------------------------------------------------------------
# 7. Agreement across algorithms
# ---------------------------------------------------------------------

algorithm_agreement_list <- list()
algorithm_index <- 1L

for (method_name in allowed_validation_methods) {
  comparison_solution_id <- paste(
    primary_representation_name,
    method_name,
    paste0("k", PRIMARY_CLUSTER_K),
    sep = "__"
  )

  if (!comparison_solution_id %in% names(cluster_solution_list)) next

  comparison_clusters <- align_cluster_vector(
    cluster_solution_list[[comparison_solution_id]]$clusters,
    primary_state_order
  )

  algorithm_agreement_list[[algorithm_index]] <-
    calculate_solution_agreement(
      reference_clusters = primary_clusters,
      candidate_clusters = comparison_clusters
    ) |>
    dplyr::mutate(
      reference_solution_id = primary_solution_id,
      comparison_solution_id = comparison_solution_id,
      comparison_method = method_name,
      is_primary_solution = comparison_solution_id == primary_solution_id,
      .before = 1
    )

  algorithm_index <- algorithm_index + 1L
}

algorithm_agreement_table <- dplyr::bind_rows(algorithm_agreement_list)

# ---------------------------------------------------------------------
# 8. Agreement across representations
# ---------------------------------------------------------------------

representation_agreement_list <- list()
representation_index <- 1L

for (representation_name in names(representation_list)) {
  comparison_solution_id <- paste(
    representation_name,
    PRIMARY_CLUSTER_METHOD,
    paste0("k", PRIMARY_CLUSTER_K),
    sep = "__"
  )

  if (!comparison_solution_id %in% names(cluster_solution_list)) next

  comparison_clusters <- align_cluster_vector(
    cluster_solution_list[[comparison_solution_id]]$clusters,
    primary_state_order
  )

  representation_agreement_list[[representation_index]] <-
    calculate_solution_agreement(
      reference_clusters = primary_clusters,
      candidate_clusters = comparison_clusters
    ) |>
    dplyr::mutate(
      reference_solution_id = primary_solution_id,
      comparison_solution_id = comparison_solution_id,
      comparison_representation = representation_name,
      is_primary_solution = comparison_solution_id == primary_solution_id,
      .before = 1
    )

  representation_index <- representation_index + 1L
}

representation_agreement_table <- dplyr::bind_rows(
  representation_agreement_list
)

# ---------------------------------------------------------------------
# 9. Pairwise agreement among all k = 3 solutions
# ---------------------------------------------------------------------

k_assignment_long <- all_cluster_assignments |>
  dplyr::filter(k == PRIMARY_CLUSTER_K) |>
  dplyr::select(State, solution_id, cluster)

k_assignments <- k_assignment_long |>
  tidyr::pivot_wider(names_from = solution_id, values_from = cluster) |>
  dplyr::arrange(match(State, primary_state_order))

solution_columns <- setdiff(names(k_assignments), "State")
cross_solution_agreement_list <- list()
cross_index <- 1L

if (length(solution_columns) >= 2L) {
  solution_pairs <- utils::combn(solution_columns, 2, simplify = FALSE)

  for (solution_pair in solution_pairs) {
    solution_1 <- solution_pair[[1]]
    solution_2 <- solution_pair[[2]]
    clusters_1 <- k_assignments[[solution_1]]
    clusters_2 <- k_assignments[[solution_2]]
    complete_rows <- stats::complete.cases(clusters_1, clusters_2)

    if (sum(complete_rows) == 0L) next

    cross_solution_agreement_list[[cross_index]] <-
      calculate_solution_agreement(
        reference_clusters = clusters_1[complete_rows],
        candidate_clusters = clusters_2[complete_rows]
      ) |>
      dplyr::mutate(
        solution_1 = solution_1,
        solution_2 = solution_2,
        n_compared = sum(complete_rows),
        .before = 1
      )

    cross_index <- cross_index + 1L
  }
}

cross_solution_agreement <- dplyr::bind_rows(
  cross_solution_agreement_list
)

# ---------------------------------------------------------------------
# 10. Bootstrap stability of primary solution
# ---------------------------------------------------------------------

if (PRIMARY_CLUSTER_METHOD != "kmeans") {
  stop("Bootstrap validation requires the primary k-means solution.")
}

message(
  "Running bootstrap validation with ",
  BOOTSTRAP_ITERATIONS,
  " iterations..."
)

primary_bootstrap_result <- run_kmeans_clusterboot(
  data_matrix = primary_representation,
  seed = VALIDATION_SEED
)

primary_cluster_jaccard <- align_bootstrap_statistics(
  bootstrap_result = primary_bootstrap_result,
  reference_clusters = primary_clusters
)

mean_primary_jaccard <- safe_mean(
  primary_cluster_jaccard$bootstrap_jaccard
)

minimum_primary_jaccard <- safe_min(
  primary_cluster_jaccard$bootstrap_jaccard
)

print(primary_cluster_jaccard)

# ---------------------------------------------------------------------
# 11. Bootstrap stability across representations
# ---------------------------------------------------------------------

representation_bootstrap_list <- list()
representation_bootstrap_objects <- list()
bootstrap_index <- 1L

for (representation_name in names(representation_list)) {

  message(
    "Bootstrap validation for representation: ",
    representation_name
  )

  representation_matrix <- as.matrix(
    representation_list[[representation_name]]
  )

  if (representation_name == primary_representation_name) {

    # Reuse the primary bootstrap result
    bootstrap_result <- primary_bootstrap_result
    bootstrap_table <- primary_cluster_jaccard

  } else {

    comparison_solution_id <- paste(
      representation_name,
      PRIMARY_CLUSTER_METHOD,
      paste0("k", PRIMARY_CLUSTER_K),
      sep = "__"
    )

    comparison_clusters <- align_cluster_vector(
      cluster_solution_list[[comparison_solution_id]]$clusters,
      rownames(representation_matrix)
    )

    bootstrap_result <- run_kmeans_clusterboot(
      data_matrix = representation_matrix,
      seed = VALIDATION_SEED + bootstrap_index
    )

    bootstrap_table <- align_bootstrap_statistics(
      bootstrap_result = bootstrap_result,
      reference_clusters = comparison_clusters
    )
  }

  representation_bootstrap_objects[[representation_name]] <-
    bootstrap_result

  representation_bootstrap_list[[bootstrap_index]] <-
    bootstrap_table |>
    dplyr::mutate(
      representation = representation_name,
      .before = 1
    )

  bootstrap_index <- bootstrap_index + 1L
}

representation_bootstrap_table <- dplyr::bind_rows(
  representation_bootstrap_list
)

representation_bootstrap_summary <-
  representation_bootstrap_table |>
  dplyr::group_by(representation) |>
  dplyr::summarise(
    mean_bootstrap_jaccard = safe_mean(bootstrap_jaccard),
    minimum_bootstrap_jaccard = safe_min(bootstrap_jaccard),
    maximum_bootstrap_jaccard = safe_max(bootstrap_jaccard),
    all_clusters_at_least_0_60 =
      all(bootstrap_jaccard >= 0.60),
    all_clusters_at_least_0_75 =
      all(bootstrap_jaccard >= 0.75),
    .groups = "drop"
  )

# ---------------------------------------------------------------------
# 12. State/UT membership consistency
# ---------------------------------------------------------------------

comparison_solution_ids <- character()

for (representation_name in names(representation_list)) {
  solution_id <- paste(
    representation_name,
    PRIMARY_CLUSTER_METHOD,
    paste0("k", PRIMARY_CLUSTER_K),
    sep = "__"
  )

  if (solution_id %in% names(cluster_solution_list)) {
    comparison_solution_ids <- c(comparison_solution_ids, solution_id)
  }
}

for (method_name in allowed_validation_methods) {
  solution_id <- paste(
    primary_representation_name,
    method_name,
    paste0("k", PRIMARY_CLUSTER_K),
    sep = "__"
  )

  if (solution_id %in% names(cluster_solution_list)) {
    comparison_solution_ids <- c(comparison_solution_ids, solution_id)
  }
}

comparison_solution_ids <- setdiff(
  unique(comparison_solution_ids),
  primary_solution_id
)

state_consistency_table <- tibble::tibble(
  State = primary_state_order,
  primary_cluster = primary_clusters
)

for (solution_id in comparison_solution_ids) {
  comparison_clusters <- align_cluster_vector(
    cluster_solution_list[[solution_id]]$clusters,
    primary_state_order
  )

  state_consistency_table[[solution_id]] <- match_cluster_labels(
    reference_clusters = primary_clusters,
    candidate_clusters = comparison_clusters
  )
}

comparison_columns <- setdiff(
  names(state_consistency_table),
  c("State", "primary_cluster")
)

if (length(comparison_columns) > 0L) {
  state_consistency_table <- state_consistency_table |>
    dplyr::rowwise() |>
    dplyr::mutate(
      matching_solutions_n = sum(
        dplyr::c_across(
          dplyr::all_of(comparison_columns)
        ) == primary_cluster,
        na.rm = TRUE
      ),
      solutions_compared_n = length(comparison_columns),
      membership_consistency_percent =
        100 * matching_solutions_n / solutions_compared_n
    ) |>
    dplyr::ungroup()
} else {
  state_consistency_table <- state_consistency_table |>
    dplyr::mutate(
      matching_solutions_n = NA_integer_,
      solutions_compared_n = 0L,
      membership_consistency_percent = NA_real_
    )
}

state_consistency_table <- state_consistency_table |>
  dplyr::left_join(cluster_metadata, by = "State") |>
  dplyr::select(
    State,
    dplyr::any_of("Region"),
    primary_cluster,
    membership_consistency_percent,
    matching_solutions_n,
    solutions_compared_n,
    dplyr::everything()
  ) |>
  dplyr::arrange(membership_consistency_percent, State)

mean_state_consistency <- safe_mean(
  state_consistency_table$membership_consistency_percent
)

states_with_consistency <- sum(
  !is.na(state_consistency_table$membership_consistency_percent)
)

states_at_least_75_percent <- sum(
  state_consistency_table$membership_consistency_percent >= 75,
  na.rm = TRUE
)

states_at_least_75_percent_proportion <- if (
  states_with_consistency == 0L
) {
  NA_real_
} else {
  states_at_least_75_percent / states_with_consistency
}

# ---------------------------------------------------------------------
# 13. Sensitivity to alternative k values
# ---------------------------------------------------------------------

maximum_candidate_k <- max(cluster_analysis_object$candidate_k)

alternative_k_values <- sort(
  unique(
    c(
      PRIMARY_CLUSTER_K - 1L,
      PRIMARY_CLUSTER_K,
      PRIMARY_CLUSTER_K + 1L,
      PRIMARY_CLUSTER_K + 2L
    )
  )
)

alternative_k_values <- alternative_k_values[
  alternative_k_values >= 2L &
    alternative_k_values <= maximum_candidate_k
]

alternative_k_summary <- cluster_analysis_object$cluster_metrics_ranked |>
  dplyr::filter(
    representation == primary_representation_name,
    method == PRIMARY_CLUSTER_METHOD,
    k %in% alternative_k_values
  ) |>
  dplyr::arrange(k)

# ---------------------------------------------------------------------
# 14. Overall validation framework
# ---------------------------------------------------------------------

primary_algorithm_ari <- algorithm_agreement_table |>
  dplyr::filter(!is_primary_solution) |>
  dplyr::summarise(
    mean_ari = safe_mean(adjusted_rand_index),
    minimum_ari = safe_min(adjusted_rand_index)
  )

primary_representation_ari <- representation_agreement_table |>
  dplyr::filter(!is_primary_solution) |>
  dplyr::summarise(
    mean_ari = safe_mean(adjusted_rand_index),
    minimum_ari = safe_min(adjusted_rand_index)
  )

primary_metric_row <- cluster_analysis_object$cluster_metrics |>
  dplyr::filter(solution_id == primary_solution_id)

if (nrow(primary_metric_row) != 1L) {
  stop("The primary solution metric row could not be identified uniquely.")
}

primary_average_silhouette <-
  primary_metric_row$average_silhouette[[1]]
primary_negative_silhouette <-
  primary_metric_row$negative_silhouette_n[[1]]

validation_decision_table <- tibble::tibble(
  criterion = c(
    "Mean bootstrap Jaccard",
    "Minimum bootstrap Jaccard",
    "Mean ARI across alternative algorithms",
    "Mean ARI across alternative representations",
    "Average silhouette width",
    "States/UTs with membership consistency at least 75%"
  ),
  observed_value = c(
    mean_primary_jaccard,
    minimum_primary_jaccard,
    primary_algorithm_ari$mean_ari[[1]],
    primary_representation_ari$mean_ari[[1]],
    primary_average_silhouette,
    states_at_least_75_percent_proportion
  ),
  suggested_threshold = c(0.75, 0.60, 0.50, 0.50, 0.25, 0.75),
  comparison_rule = rep(">=", 6L)
) |>
  dplyr::mutate(
    favourable = dplyr::case_when(
      is.na(observed_value) ~ NA,
      comparison_rule == ">=" ~ observed_value >= suggested_threshold,
      TRUE ~ NA
    )
  )

favourable_criteria_n <- sum(
  validation_decision_table$favourable,
  na.rm = TRUE
)

total_criteria_n <- sum(
  !is.na(validation_decision_table$favourable)
)

validation_support_level <- dplyr::case_when(
  total_criteria_n == 0L ~ "Not assessable",
  favourable_criteria_n == total_criteria_n ~ "Strong support",
  favourable_criteria_n >= ceiling(0.67 * total_criteria_n) ~
    "Moderate support",
  favourable_criteria_n >= ceiling(0.50 * total_criteria_n) ~
    "Qualified support",
  TRUE ~ "Weak support"
)

# ---------------------------------------------------------------------
# 15. Agreement heatmap
# ---------------------------------------------------------------------

if (nrow(cross_solution_agreement) > 0L) {
  agreement_heatmap_data <- cross_solution_agreement |>
    dplyr::select(solution_1, solution_2, adjusted_rand_index)

  heatmap_solution_names <- sort(
    unique(
      c(
        agreement_heatmap_data$solution_1,
        agreement_heatmap_data$solution_2
      )
    )
  )

  diagonal_data <- tibble::tibble(
    solution_1 = heatmap_solution_names,
    solution_2 = heatmap_solution_names,
    adjusted_rand_index = 1
  )

  reverse_data <- agreement_heatmap_data |>
    dplyr::transmute(
      solution_1 = solution_2,
      solution_2 = solution_1,
      adjusted_rand_index = adjusted_rand_index
    )

  agreement_heatmap_data <- dplyr::bind_rows(
    agreement_heatmap_data,
    reverse_data,
    diagonal_data
  )

  agreement_heatmap_plot <- ggplot2::ggplot(
    agreement_heatmap_data,
    ggplot2::aes(
      x = solution_1,
      y = solution_2,
      fill = adjusted_rand_index
    )
  ) +
    ggplot2::geom_tile() +
    ggplot2::geom_text(
      ggplot2::aes(label = sprintf("%.2f", adjusted_rand_index)),
      size = 2.3
    ) +
    ggplot2::scale_fill_gradient(limits = c(-1, 1)) +
    ggplot2::labs(
      title = "Agreement among three-cluster solutions",
      subtitle = "Adjusted Rand Index across methods and representations",
      x = NULL,
      y = NULL,
      fill = "ARI"
    ) +
    ggplot2::theme(
      plot.title.position = "plot",
      axis.text.x = ggplot2::element_text(
        angle = 45,
        hjust = 1,
        size = 7
      ),
      axis.text.y = ggplot2::element_text(size = 7)
    )

  ggplot2::ggsave(
    here::here(
      "outputs", "figures",
      "cluster_validation_ari_heatmap.png"
    ),
    agreement_heatmap_plot,
    width = 12,
    height = 10,
    units = "in",
    dpi = 300
  )
}

# ---------------------------------------------------------------------
# 16. Bootstrap Jaccard plot
# ---------------------------------------------------------------------

bootstrap_jaccard_plot <- representation_bootstrap_table |>
  dplyr::mutate(cluster = factor(cluster)) |>
  ggplot2::ggplot(
    ggplot2::aes(
      x = representation,
      y = bootstrap_jaccard,
      shape = cluster,
      group = cluster
    )
  ) +
  ggplot2::geom_hline(
    yintercept = 0.60,
    linetype = "dashed",
    linewidth = 0.5
  ) +
  ggplot2::geom_hline(
    yintercept = 0.75,
    linetype = "dotted",
    linewidth = 0.5
  ) +
  ggplot2::geom_point(size = 3) +
  ggplot2::geom_line(linewidth = 0.6) +
  ggplot2::scale_y_continuous(limits = c(0, 1)) +
  ggplot2::labs(
    title = "Bootstrap stability of three-cluster solutions",
    subtitle = "Jaccard similarity by cluster and data representation",
    x = "Data representation",
    y = "Bootstrap Jaccard similarity",
    shape = "Cluster"
  ) +
  ggplot2::theme(
    plot.title.position = "plot",
    legend.position = "bottom",
    axis.text.x = ggplot2::element_text(angle = 30, hjust = 1)
  )

ggplot2::ggsave(
  here::here(
    "outputs", "figures",
    "cluster_validation_bootstrap_jaccard.png"
  ),
  bootstrap_jaccard_plot,
  width = 10,
  height = 7,
  units = "in",
  dpi = 300
)

# ---------------------------------------------------------------------
# 17. State membership-consistency plot
# ---------------------------------------------------------------------

state_consistency_plot_data <- state_consistency_table |>
  dplyr::mutate(
    State = forcats::fct_reorder(
      State,
      membership_consistency_percent
    )
  )

state_consistency_plot <- ggplot2::ggplot(
  state_consistency_plot_data,
  ggplot2::aes(
    x = membership_consistency_percent,
    y = State
  )
) +
  ggplot2::geom_col() +
  ggplot2::geom_vline(
    xintercept = 75,
    linetype = "dashed",
    linewidth = 0.5
  ) +
  ggplot2::scale_x_continuous(limits = c(0, 100)) +
  ggplot2::labs(
    title = "Consistency of State and Union Territory membership",
    subtitle = paste0("Agreement with ", primary_solution_id),
    x = "Membership consistency across comparison solutions (%)",
    y = NULL
  ) +
  ggplot2::theme(
    plot.title.position = "plot",
    axis.text.y = ggplot2::element_text(size = 7)
  )

ggplot2::ggsave(
  here::here(
    "outputs", "figures",
    "cluster_validation_state_consistency.png"
  ),
  state_consistency_plot,
  width = 10,
  height = 10,
  units = "in",
  dpi = 300
)

# ---------------------------------------------------------------------
# 18. Export validation tables
# ---------------------------------------------------------------------

readr::write_csv(
  algorithm_agreement_table,
  here::here(
    "outputs", "tables",
    "cluster_validation_algorithm_agreement.csv"
  )
)

readr::write_csv(
  representation_agreement_table,
  here::here(
    "outputs", "tables",
    "cluster_validation_representation_agreement.csv"
  )
)

readr::write_csv(
  cross_solution_agreement,
  here::here(
    "outputs", "supplementary",
    "cluster_validation_cross_solution_ari.csv"
  )
)

readr::write_csv(
  primary_cluster_jaccard,
  here::here(
    "outputs", "tables",
    "cluster_validation_primary_bootstrap_jaccard.csv"
  )
)

readr::write_csv(
  representation_bootstrap_table,
  here::here(
    "outputs", "tables",
    "cluster_validation_bootstrap_by_representation.csv"
  )
)

readr::write_csv(
  representation_bootstrap_summary,
  here::here(
    "outputs", "tables",
    "cluster_validation_bootstrap_summary.csv"
  )
)

readr::write_csv(
  state_consistency_table,
  here::here(
    "outputs", "clusters",
    "cluster_validation_state_membership_consistency.csv"
  )
)

readr::write_csv(
  alternative_k_summary,
  here::here(
    "outputs", "tables",
    "cluster_validation_alternative_k_summary.csv"
  )
)

readr::write_csv(
  validation_decision_table,
  here::here(
    "outputs", "tables",
    "cluster_validation_decision_framework.csv"
  )
)

# ---------------------------------------------------------------------
# 19. Create validation summary
# ---------------------------------------------------------------------

format_number <- function(x, digits = 3L) {
  if (length(x) == 0L || is.na(x)) return("Not available")
  format(round(x, digits), nsmall = digits)
}

cluster_validation_summary <- c(
  "NFHS-6 CLUSTER-VALIDATION SUMMARY",
  "=================================",
  "",
  paste("Date:", Sys.Date()),
  paste("Primary representation:", primary_representation_name),
  paste("Primary method:", PRIMARY_CLUSTER_METHOD),
  paste("Primary number of clusters:", PRIMARY_CLUSTER_K),
  paste("Primary solution ID:", primary_solution_id),
  paste("Bootstrap iterations:", BOOTSTRAP_ITERATIONS),
  "",
  "BOOTSTRAP STABILITY",
  "-------------------",
  paste(
    "Mean primary-cluster Jaccard:",
    format_number(mean_primary_jaccard)
  ),
  paste(
    "Minimum primary-cluster Jaccard:",
    format_number(minimum_primary_jaccard)
  ),
  "",
  "ALGORITHM AGREEMENT",
  "-------------------",
  paste(
    "Mean ARI across alternative algorithms:",
    format_number(primary_algorithm_ari$mean_ari[[1]])
  ),
  paste(
    "Minimum ARI across alternative algorithms:",
    format_number(primary_algorithm_ari$minimum_ari[[1]])
  ),
  "",
  "REPRESENTATION AGREEMENT",
  "------------------------",
  paste(
    "Mean ARI across alternative representations:",
    format_number(primary_representation_ari$mean_ari[[1]])
  ),
  paste(
    "Minimum ARI across alternative representations:",
    format_number(primary_representation_ari$minimum_ari[[1]])
  ),
  "",
  "STATE/UT MEMBERSHIP CONSISTENCY",
  "-------------------------------",
  paste(
    "Mean membership consistency (%):",
    format_number(mean_state_consistency, 1L)
  ),
  paste(
    "States/UTs with consistency >=75%:",
    states_at_least_75_percent,
    "of",
    states_with_consistency
  ),
  "",
  "INTERNAL SEPARATION",
  "-------------------",
  paste(
    "Average silhouette width:",
    format_number(primary_average_silhouette)
  ),
  paste(
    "Negative silhouette observations:",
    primary_negative_silhouette
  ),
  "",
  "OVERALL VALIDATION ASSESSMENT",
  "-----------------------------",
  paste(
    "Favourable criteria:",
    favourable_criteria_n,
    "of",
    total_criteria_n
  ),
  paste(
    "Validation support level:",
    validation_support_level
  ),
  "",
  "INTERPRETATION NOTE",
  "-------------------",
  paste(
    "Manual subsample validation was not used because the dataset",
    "contains only 35 ecological units and includes a small cluster.",
    "The final typology should be confirmed after jointly reviewing",
    "bootstrap stability, algorithm and representation agreement,",
    "State/UT membership consistency, cluster profiles, and substantive",
    "public-health interpretability."
  )
)

readr::write_lines(
  cluster_validation_summary,
  here::here(
    "outputs", "tables",
    "cluster_validation_summary.txt"
  )
)

# ---------------------------------------------------------------------
# 20. Save validation object
# ---------------------------------------------------------------------

cluster_validation_object <- list(
  analysis_date = Sys.Date(),
  validation_seed = VALIDATION_SEED,
  bootstrap_iterations = BOOTSTRAP_ITERATIONS,
  primary_solution_id = primary_solution_id,
  primary_representation = primary_representation_name,
  primary_method = PRIMARY_CLUSTER_METHOD,
  primary_k = PRIMARY_CLUSTER_K,
  primary_clusters = primary_clusters,
  algorithm_agreement = algorithm_agreement_table,
  representation_agreement = representation_agreement_table,
  cross_solution_agreement = cross_solution_agreement,
  primary_bootstrap_result = primary_bootstrap_result,
  primary_cluster_jaccard = primary_cluster_jaccard,
  representation_bootstrap_objects = representation_bootstrap_objects,
  representation_bootstrap_table = representation_bootstrap_table,
  representation_bootstrap_summary = representation_bootstrap_summary,
  state_membership_consistency = state_consistency_table,
  alternative_k_summary = alternative_k_summary,
  validation_decision_table = validation_decision_table,
  favourable_criteria_n = favourable_criteria_n,
  total_criteria_n = total_criteria_n,
  validation_support_level = validation_support_level,
  manual_subsampling_used = FALSE,
  final_solution_confirmed = FALSE
)

saveRDS(
  cluster_validation_object,
  here::here(
    "data", "processed",
    "cluster_validation.rds"
  )
)

# ---------------------------------------------------------------------
# 21. Completion message
# ---------------------------------------------------------------------

message("Cluster validation complete.")
message("Validated primary solution: ", primary_solution_id)
message("Validation support level: ", validation_support_level)
message("Review these outputs:")
message("  outputs/tables/cluster_validation_summary.txt")
message("  outputs/tables/cluster_validation_primary_bootstrap_jaccard.csv")
message("  outputs/tables/cluster_validation_algorithm_agreement.csv")
message("  outputs/tables/cluster_validation_representation_agreement.csv")
message("  outputs/clusters/cluster_validation_state_membership_consistency.csv")
message(
  "Do not assign substantive cluster names until ",
  "10_cluster_characterization.R has been completed."
)
