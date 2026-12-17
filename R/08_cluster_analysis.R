# R/08_cluster_analysis_revised.R ---------------------------------------
# Revised for efficiency, reproducibility, and downstream validation.
# Purpose:
# Conduct exploratory cluster analysis of Indian States and Union
# Territories using NFHS-6 health-transition indicators.
#
# Primary representation:
# - First 3 principal components, selected by parallel analysis.
#
# Sensitivity representations:
# - First 5 PCs, explaining at least 70% of total variance.
# - First 7 PCs, explaining at least 80% of total variance.
# - All 30 standardized indicators.
#
# Clustering algorithms:
# - K-means
# - Partitioning Around Medoids (PAM)
# - Hierarchical clustering using Ward's minimum-variance method
#
# Candidate number of clusters:
# - k = 2 to 6
#
# Internal evaluation indices:
# - Average silhouette width
# - Calinski-Harabasz index
# - Dunn index
# - Within-cluster sum of squares
# - Minimum cluster size
# - Maximum-to-minimum cluster-size ratio
#
# Important:
# - This script identifies candidate cluster solutions.
# - It does not automatically finalize the epidemiological typology.
# - Final selection must also consider cluster stability,
#   interpretability, geographic coherence, and sensitivity analyses.

# -----------------------------------------------------------------------
# 1. Run prerequisite script
# -----------------------------------------------------------------------

source(
  here::here(
    "R",
    "07_dimension_reduction.R"
  )
)

analysis_start_time <- Sys.time()

message("Starting cluster analysis...")

# -----------------------------------------------------------------------
# 2. Confirm required objects
# -----------------------------------------------------------------------

required_objects <- c(
  "dimension_reduction_object",
  "pca_model",
  "pca_metadata",
  "pca_data",
  "pca_scaled",
  "score_table"
)

missing_objects <- required_objects[
  !vapply(
    required_objects,
    exists,
    logical(1),
    inherits = TRUE
  )
]

if (length(missing_objects) > 0L) {
  stop(
    "Required objects are unavailable: ",
    paste(
      missing_objects,
      collapse = ", "
    ),
    ". Run the preceding scripts first."
  )
}

# -----------------------------------------------------------------------
# 3. Set clustering options
# -----------------------------------------------------------------------

if (!exists("CLUSTER_SEED", inherits = TRUE)) {
  CLUSTER_SEED <- 2026L
}

if (!exists("CLUSTER_K_MIN", inherits = TRUE)) {
  CLUSTER_K_MIN <- 2L
}

if (!exists("CLUSTER_K_MAX", inherits = TRUE)) {
  CLUSTER_K_MAX <- 6L
}

if (!exists("KMEANS_NSTART", inherits = TRUE)) {
  KMEANS_NSTART <- 100L
}

if (!exists("KMEANS_ITER_MAX", inherits = TRUE)) {
  KMEANS_ITER_MAX <- 1000L
}

if (!exists("PRIMARY_PCA_COMPONENTS", inherits = TRUE)) {
  PRIMARY_PCA_COMPONENTS <- 3L
}

if (!exists(
  "SENSITIVITY_PCA_COMPONENTS",
  inherits = TRUE
)) {
  SENSITIVITY_PCA_COMPONENTS <- c(
    5L,
    7L
  )
}

if (!exists("PRIMARY_CLUSTER_METHOD", inherits = TRUE)) {
  PRIMARY_CLUSTER_METHOD <- "kmeans"
}

if (!exists("PRIMARY_CLUSTER_K", inherits = TRUE)) {
  PRIMARY_CLUSTER_K <- 3L
}

allowed_cluster_methods <- c(
  "kmeans",
  "pam",
  "ward_d2"
)

if (!PRIMARY_CLUSTER_METHOD %in% allowed_cluster_methods) {
  stop(
    "PRIMARY_CLUSTER_METHOD must be one of: ",
    paste(
      allowed_cluster_methods,
      collapse = ", "
    )
  )
}

if (
  !is.numeric(CLUSTER_K_MIN) ||
  !is.numeric(CLUSTER_K_MAX) ||
  length(CLUSTER_K_MIN) != 1L ||
  length(CLUSTER_K_MAX) != 1L ||
  is.na(CLUSTER_K_MIN) ||
  is.na(CLUSTER_K_MAX) ||
  CLUSTER_K_MIN < 2L ||
  CLUSTER_K_MAX <= CLUSTER_K_MIN
) {
  stop(
    "CLUSTER_K_MIN and CLUSTER_K_MAX define an invalid range."
  )
}

if (exists("CLUSTER_K_RANGE", inherits = TRUE)) {
  candidate_k <- sort(unique(as.integer(CLUSTER_K_RANGE)))

  if (
    length(candidate_k) == 0L ||
    anyNA(candidate_k) ||
    any(candidate_k < 2L)
  ) {
    stop("CLUSTER_K_RANGE must contain valid integers of at least 2.")
  }
} else {
  candidate_k <- seq.int(
    from = CLUSTER_K_MIN,
    to = CLUSTER_K_MAX
  )
}

CLUSTER_K_MIN <- min(candidate_k)
CLUSTER_K_MAX <- max(candidate_k)

if (!PRIMARY_CLUSTER_K %in% candidate_k) {
  stop(
    "PRIMARY_CLUSTER_K must be included in the candidate cluster range."
  )
}

set.seed(CLUSTER_SEED)

# -----------------------------------------------------------------------
# 4. Create output directories
# -----------------------------------------------------------------------

output_directories <- c(
  here::here(
    "outputs",
    "tables"
  ),
  here::here(
    "outputs",
    "figures"
  ),
  here::here(
    "outputs",
    "supplementary"
  ),
  here::here(
    "outputs",
    "clusters"
  ),
  here::here(
    "data",
    "processed"
  )
)

purrr::walk(
  output_directories,
  dir.create,
  recursive = TRUE,
  showWarnings = FALSE
)

# -----------------------------------------------------------------------
# 5. Prepare geographic metadata
# -----------------------------------------------------------------------

cluster_metadata <- pca_metadata |>
  dplyr::select(
    State,
    dplyr::any_of("Region")
  )

if (!"State" %in% names(cluster_metadata)) {
  stop(
    "The PCA metadata do not contain a State column."
  )
}

if (anyNA(cluster_metadata$State)) {
  stop(
    "Missing State names were found in the clustering metadata."
  )
}

if (anyDuplicated(cluster_metadata$State) > 0L) {
  stop(
    "State names are duplicated in the clustering metadata."
  )
}

n_units <- nrow(cluster_metadata)

if (CLUSTER_K_MAX >= n_units) {
  stop(
    "CLUSTER_K_MAX must be smaller than the number of ",
    "geographic units."
  )
}

# -----------------------------------------------------------------------
# 6. Prepare clustering representations
# -----------------------------------------------------------------------

available_pc_count <- ncol(
  pca_model$x
)

if (PRIMARY_PCA_COMPONENTS > available_pc_count) {
  stop(
    "PRIMARY_PCA_COMPONENTS exceeds the number of available PCs."
  )
}

if (PRIMARY_PCA_COMPONENTS < 2L) {
  stop(
    "At least two principal components are required for clustering."
  )
}

valid_sensitivity_pc_counts <-
  SENSITIVITY_PCA_COMPONENTS[
    SENSITIVITY_PCA_COMPONENTS <= available_pc_count &
      SENSITIVITY_PCA_COMPONENTS >
      PRIMARY_PCA_COMPONENTS
  ]

valid_sensitivity_pc_counts <- sort(
  unique(
    valid_sensitivity_pc_counts
  )
)

representation_list <- list()

# Primary PCA representation
primary_pc_names <- paste0(
  "PC",
  seq_len(PRIMARY_PCA_COMPONENTS)
)

primary_representation_name <- paste0(
  "PCA_",
  PRIMARY_PCA_COMPONENTS,
  "PC"
)

representation_list[[primary_representation_name]] <-
  pca_model$x[
    ,
    primary_pc_names,
    drop = FALSE
  ]

# Sensitivity PCA representations
if (length(valid_sensitivity_pc_counts) > 0L) {

  for (pc_count in valid_sensitivity_pc_counts) {

    representation_name <- paste0(
      "PCA_",
      pc_count,
      "PC"
    )

    component_names <- paste0(
      "PC",
      seq_len(pc_count)
    )

    representation_list[[representation_name]] <-
      pca_model$x[
        ,
        component_names,
        drop = FALSE
      ]
  }
}

# All 30 standardized indicators
representation_list[["All_30_Indicators"]] <-
  as.matrix(pca_scaled)

# Confirm integrity and row alignment
for (representation_name in names(representation_list)) {

  representation_matrix <-
    representation_list[[representation_name]]

  if (!is.matrix(representation_matrix)) {
    representation_matrix <- as.matrix(
      representation_matrix
    )
  }

  storage.mode(representation_matrix) <- "double"

  if (nrow(representation_matrix) != n_units) {
    stop(
      "Row-count mismatch in representation: ",
      representation_name,
      ". Expected ",
      n_units,
      " rows but found ",
      nrow(representation_matrix),
      "."
    )
  }

  if (anyNA(representation_matrix)) {
    stop(
      "Missing values remain in representation: ",
      representation_name
    )
  }

  if (any(!is.finite(representation_matrix))) {
    stop(
      "Non-finite values were found in representation: ",
      representation_name
    )
  }

  rownames(representation_matrix) <-
    cluster_metadata$State

  representation_list[[representation_name]] <-
    representation_matrix
}

# -----------------------------------------------------------------------
# 7. Precompute one Euclidean distance object per representation
# -----------------------------------------------------------------------

representation_distance_list <- lapply(
  representation_list,
  stats::dist,
  method = "euclidean"
)

# -----------------------------------------------------------------------
# 8. Define Calinski-Harabasz function
# -----------------------------------------------------------------------

calculate_calinski_harabasz <- function(
    data_matrix,
    cluster_vector
) {

  data_matrix <- as.matrix(
    data_matrix
  )

  cluster_vector <- as.integer(
    as.factor(cluster_vector)
  )

  n <- nrow(
    data_matrix
  )

  k <- length(
    unique(cluster_vector)
  )

  if (
    k < 2L ||
    k >= n
  ) {
    return(NA_real_)
  }

  overall_centroid <- colMeans(
    data_matrix
  )

  within_ss <- 0
  between_ss <- 0

  for (
    cluster_id in sort(
      unique(cluster_vector)
    )
  ) {

    cluster_data <- data_matrix[
      cluster_vector == cluster_id,
      ,
      drop = FALSE
    ]

    cluster_centroid <- colMeans(
      cluster_data
    )

    cluster_n <- nrow(
      cluster_data
    )

    within_ss <- within_ss +
      sum(
        rowSums(
          sweep(
            cluster_data,
            MARGIN = 2,
            STATS = cluster_centroid,
            FUN = "-"
          )^2
        )
      )

    between_ss <- between_ss +
      cluster_n *
      sum(
        (
          cluster_centroid -
            overall_centroid
        )^2
      )
  }

  if (
    !is.finite(within_ss) ||
    within_ss <= 0
  ) {
    return(NA_real_)
  }

  (
    between_ss /
      (k - 1)
  ) /
    (
      within_ss /
        (n - k)
    )
}

# -----------------------------------------------------------------------
# 8. Define Dunn-index function
# -----------------------------------------------------------------------

calculate_dunn_index <- function(
    distance_object,
    cluster_vector
) {

  distance_full <- as.matrix(
    distance_object
  )

  cluster_vector <- as.integer(
    as.factor(cluster_vector)
  )

  cluster_ids <- sort(
    unique(cluster_vector)
  )

  if (length(cluster_ids) < 2L) {
    return(NA_real_)
  }

  within_diameters <- vapply(
    cluster_ids,
    function(cluster_id) {

      members <- which(
        cluster_vector == cluster_id
      )

      if (length(members) <= 1L) {
        return(0)
      }

      max(
        distance_full[
          members,
          members,
          drop = FALSE
        ],
        na.rm = TRUE
      )
    },
    numeric(1)
  )

  maximum_within_diameter <- max(
    within_diameters,
    na.rm = TRUE
  )

  between_distances <- numeric()

  if (length(cluster_ids) >= 2L) {

    for (
      i in seq_len(
        length(cluster_ids) - 1L
      )
    ) {

      for (
        j in seq.int(
          i + 1L,
          length(cluster_ids)
        )
      ) {

        members_i <- which(
          cluster_vector ==
            cluster_ids[i]
        )

        members_j <- which(
          cluster_vector ==
            cluster_ids[j]
        )

        between_distances <- c(
          between_distances,
          min(
            distance_full[
              members_i,
              members_j,
              drop = FALSE
            ],
            na.rm = TRUE
          )
        )
      }
    }
  }

  if (length(between_distances) == 0L) {
    return(NA_real_)
  }

  minimum_between_distance <- min(
    between_distances,
    na.rm = TRUE
  )

  if (
    !is.finite(maximum_within_diameter) ||
    maximum_within_diameter <= 0
  ) {
    return(NA_real_)
  }

  minimum_between_distance /
    maximum_within_diameter
}

# -----------------------------------------------------------------------
# 9. Define within-cluster sum-of-squares function
# -----------------------------------------------------------------------

calculate_total_within_ss <- function(
    data_matrix,
    cluster_vector
) {

  data_matrix <- as.matrix(
    data_matrix
  )

  cluster_vector <- as.integer(
    as.factor(cluster_vector)
  )

  sum(
    vapply(
      sort(
        unique(cluster_vector)
      ),
      function(cluster_id) {

        cluster_data <- data_matrix[
          cluster_vector == cluster_id,
          ,
          drop = FALSE
        ]

        cluster_centroid <- colMeans(
          cluster_data
        )

        sum(
          rowSums(
            sweep(
              cluster_data,
              MARGIN = 2,
              STATS = cluster_centroid,
              FUN = "-"
            )^2
          )
        )
      },
      numeric(1)
    )
  )
}

# -----------------------------------------------------------------------
# 10. Define cluster-metric function
# -----------------------------------------------------------------------

calculate_cluster_metrics <- function(
    data_matrix,
    cluster_vector,
    distance_object
) {

  cluster_vector <- as.integer(
    as.factor(cluster_vector)
  )

  cluster_sizes <- table(
    cluster_vector
  )

  silhouette_object <- cluster::silhouette(
    cluster_vector,
    distance_object
  )

  silhouette_values <- silhouette_object[
    ,
    "sil_width"
  ]

  tibble::tibble(
    number_of_clusters = length(
      unique(cluster_vector)
    ),
    average_silhouette = mean(
      silhouette_values,
      na.rm = TRUE
    ),
    median_silhouette = stats::median(
      silhouette_values,
      na.rm = TRUE
    ),
    minimum_silhouette = min(
      silhouette_values,
      na.rm = TRUE
    ),
    negative_silhouette_n = sum(
      silhouette_values < 0,
      na.rm = TRUE
    ),
    negative_silhouette_percent =
      100 *
      mean(
        silhouette_values < 0,
        na.rm = TRUE
      ),
    calinski_harabasz =
      calculate_calinski_harabasz(
        data_matrix = data_matrix,
        cluster_vector = cluster_vector
      ),
    dunn_index =
      calculate_dunn_index(
        distance_object = distance_object,
        cluster_vector = cluster_vector
      ),
    total_within_ss =
      calculate_total_within_ss(
        data_matrix = data_matrix,
        cluster_vector = cluster_vector
      ),
    minimum_cluster_size = min(
      cluster_sizes
    ),
    maximum_cluster_size = max(
      cluster_sizes
    ),
    cluster_size_ratio =
      max(cluster_sizes) /
      min(cluster_sizes)
  )
}

# -----------------------------------------------------------------------
# 11. Define clustering function
# -----------------------------------------------------------------------

fit_cluster_solution <- function(
    data_matrix,
    distance_object,
    method,
    k,
    seed
) {

  data_matrix <- as.matrix(
    data_matrix
  )

  if (!inherits(distance_object, "dist")) {
    stop("distance_object must inherit from class 'dist'.")
  }

  if (attr(distance_object, "Size") != nrow(data_matrix)) {
    stop("Distance object size does not match the data matrix.")
  }

  if (method == "kmeans") {

    set.seed(seed)

    model <- stats::kmeans(
      x = data_matrix,
      centers = k,
      nstart = KMEANS_NSTART,
      iter.max = KMEANS_ITER_MAX,
      algorithm = "Hartigan-Wong"
    )

    cluster_vector <- model$cluster

  } else if (method == "pam") {

    model <- cluster::pam(
      x = distance_object,
      k = k,
      diss = TRUE,
      cluster.only = FALSE
    )

    cluster_vector <- model$clustering

  } else if (method == "ward_d2") {

    model <- stats::hclust(
      d = distance_object,
      method = "ward.D2"
    )

    cluster_vector <- stats::cutree(
      tree = model,
      k = k
    )

  } else {

    stop(
      "Unsupported clustering method: ",
      method
    )
  }

  cluster_vector <- as.integer(
    as.factor(cluster_vector)
  )

  names(cluster_vector) <- rownames(
    data_matrix
  )

  metrics <- calculate_cluster_metrics(
    data_matrix = data_matrix,
    cluster_vector = cluster_vector,
    distance_object = distance_object
  )

  observed_k <- length(unique(cluster_vector))

  if (observed_k != k) {
    stop(
      "The fitted solution produced ",
      observed_k,
      " clusters instead of the requested ",
      k,
      "."
    )
  }

  list(
    method = method,
    k = k,
    model = model,
    clusters = cluster_vector,
    metrics = metrics
  )
}

# -----------------------------------------------------------------------
# 12. Fit all candidate clustering solutions
# -----------------------------------------------------------------------

cluster_solution_list <- list()
cluster_metrics_list <- list()
cluster_assignment_list <- list()
cluster_failure_list <- list()

solution_index <- 1L
attempt_index <- 1L
failure_index <- 1L

for (representation_name in names(representation_list)) {

  message(
    "Analysing representation: ",
    representation_name
  )

  representation_matrix <-
    representation_list[[representation_name]]

  representation_distance <-
    representation_distance_list[[representation_name]]

  for (method_name in allowed_cluster_methods) {

    for (k_value in candidate_k) {

      solution_seed <-
        CLUSTER_SEED +
        attempt_index

      failure_message <- NULL

      solution <- tryCatch(
        fit_cluster_solution(
          data_matrix = representation_matrix,
          distance_object = representation_distance,
          method = method_name,
          k = k_value,
          seed = solution_seed
        ),
        error = function(e) {
          failure_message <<- conditionMessage(e)
          NULL
        }
      )

      if (is.null(solution)) {
        warning(
          "Clustering failed for ",
          representation_name,
          ", ",
          method_name,
          ", k = ",
          k_value,
          ": ",
          failure_message
        )

        cluster_failure_list[[failure_index]] <- tibble::tibble(
          representation = representation_name,
          method = method_name,
          k = k_value,
          random_seed = solution_seed,
          error_message = failure_message
        )

        failure_index <- failure_index + 1L
        attempt_index <- attempt_index + 1L
        next
      }

      solution_id <- paste(
        representation_name,
        method_name,
        paste0(
          "k",
          k_value
        ),
        sep = "__"
      )

      cluster_solution_list[[solution_id]] <-
        solution

      cluster_metrics_list[[solution_index]] <-
        solution$metrics |>
        dplyr::mutate(
          solution_id = solution_id,
          representation = representation_name,
          method = method_name,
          k = k_value,
          random_seed = solution_seed,
          .before = 1
        )

      cluster_assignment_list[[solution_index]] <-
        tibble::tibble(
          State = names(
            solution$clusters
          ),
          solution_id = solution_id,
          representation = representation_name,
          method = method_name,
          k = k_value,
          cluster = as.integer(
            solution$clusters
          )
        )

      solution_index <-
        solution_index + 1L

      attempt_index <-
        attempt_index + 1L
    }
  }
}

cluster_metrics <- dplyr::bind_rows(
  cluster_metrics_list
)

all_cluster_assignments <- dplyr::bind_rows(
  cluster_assignment_list
)

cluster_failure_log <- dplyr::bind_rows(
  cluster_failure_list
)

if (nrow(cluster_metrics) == 0L) {
  stop(
    "No clustering solution was completed successfully."
  )
}

all_cluster_assignments <-
  all_cluster_assignments |>
  dplyr::left_join(
    cluster_metadata,
    by = "State"
  ) |>
  dplyr::select(
    State,
    dplyr::any_of("Region"),
    representation,
    method,
    k,
    cluster,
    solution_id
  )

# -----------------------------------------------------------------------
# 13. Rank candidate solutions
# -----------------------------------------------------------------------

cluster_metrics_ranked <- cluster_metrics |>
  dplyr::group_by(
    representation
  ) |>
  dplyr::mutate(
    rank_silhouette = rank(
      -average_silhouette,
      ties.method = "min",
      na.last = "keep"
    ),
    rank_calinski_harabasz = rank(
      -calinski_harabasz,
      ties.method = "min",
      na.last = "keep"
    ),
    rank_dunn = rank(
      -dunn_index,
      ties.method = "min",
      na.last = "keep"
    ),
    rank_negative_silhouette = rank(
      negative_silhouette_percent,
      ties.method = "min",
      na.last = "keep"
    ),
    rank_cluster_balance = rank(
      cluster_size_ratio,
      ties.method = "min",
      na.last = "keep"
    )
  ) |>
  dplyr::rowwise() |>
  dplyr::mutate(
    composite_rank_score = mean(
      c(
        rank_silhouette,
        rank_calinski_harabasz,
        rank_dunn,
        rank_negative_silhouette,
        rank_cluster_balance
      ),
      na.rm = TRUE
    )
  ) |>
  dplyr::ungroup() |>
  dplyr::arrange(
    representation,
    composite_rank_score,
    dplyr::desc(
      average_silhouette
    )
  )

# -----------------------------------------------------------------------
# 14. Identify leading solution for each representation
# -----------------------------------------------------------------------

best_solution_by_representation <-
  cluster_metrics_ranked |>
  dplyr::group_by(
    representation
  ) |>
  dplyr::slice_min(
    order_by = composite_rank_score,
    n = 1,
    with_ties = FALSE
  ) |>
  dplyr::ungroup()

primary_candidate_table <-
  cluster_metrics_ranked |>
  dplyr::filter(
    representation ==
      primary_representation_name
  ) |>
  dplyr::arrange(
    composite_rank_score,
    dplyr::desc(
      average_silhouette
    )
  )

if (nrow(primary_candidate_table) == 0L) {
  stop(
    "No valid solutions were obtained for the primary PCA representation."
  )
}

best_primary_candidate <-
  primary_candidate_table |>
  dplyr::slice_head(
    n = 1
  )

recommended_k_internal <-
  best_primary_candidate$k[[1]]

recommended_method_internal <-
  best_primary_candidate$method[[1]]

recommended_solution_id <-
  best_primary_candidate$solution_id[[1]]

message(
  "Leading internal-index solution for the primary representation: ",
  recommended_method_internal,
  ", k = ",
  recommended_k_internal,
  "."
)

message(
  "This recommendation remains provisional until cluster ",
  "stability and substantive interpretation are assessed."
)

# -----------------------------------------------------------------------
# 15. Extract predefined primary-method results
# -----------------------------------------------------------------------

predefined_primary_solution_id <- paste(
  primary_representation_name,
  PRIMARY_CLUSTER_METHOD,
  paste0("k", PRIMARY_CLUSTER_K),
  sep = "__"
)

if (!predefined_primary_solution_id %in% names(cluster_solution_list)) {
  stop(
    "The predefined primary solution was not fitted successfully: ",
    predefined_primary_solution_id
  )
}

predefined_primary_solution <-
  cluster_solution_list[[predefined_primary_solution_id]]

primary_method_metrics <-
  cluster_metrics_ranked |>
  dplyr::filter(
    representation ==
      primary_representation_name,
    method ==
      PRIMARY_CLUSTER_METHOD
  ) |>
  dplyr::arrange(
    k
  )

primary_method_assignments <-
  all_cluster_assignments |>
  dplyr::filter(
    representation ==
      primary_representation_name,
    method ==
      PRIMARY_CLUSTER_METHOD
  )

# -----------------------------------------------------------------------
# 16. Create cluster-size table
# -----------------------------------------------------------------------

cluster_size_table <-
  all_cluster_assignments |>
  dplyr::count(
    representation,
    method,
    k,
    cluster,
    name = "cluster_n"
  ) |>
  dplyr::group_by(
    representation,
    method,
    k
  ) |>
  dplyr::mutate(
    cluster_percent =
      100 *
      cluster_n /
      sum(cluster_n)
  ) |>
  dplyr::ungroup() |>
  dplyr::arrange(
    representation,
    method,
    k,
    cluster
  )

# -----------------------------------------------------------------------
# 17. Calculate cluster centroids for each solution
# -----------------------------------------------------------------------

cluster_centroid_list <- list()
centroid_index <- 1L

for (representation_name in names(representation_list)) {

  representation_matrix <-
    representation_list[[representation_name]]

  representation_df <-
    as.data.frame(
      representation_matrix
    ) |>
    tibble::rownames_to_column(
      "State"
    ) |>
    tibble::as_tibble()

  assignments_subset <-
    all_cluster_assignments |>
    dplyr::filter(
      representation ==
        representation_name
    )

  solution_names <- unique(
    assignments_subset$solution_id
  )

  for (solution_name in solution_names) {

    solution_assignments <-
      assignments_subset |>
      dplyr::filter(
        solution_id ==
          solution_name
      ) |>
      dplyr::select(
        State,
        cluster,
        method,
        k,
        solution_id
      )

    centroid_table <-
      representation_df |>
      dplyr::left_join(
        solution_assignments,
        by = "State"
      ) |>
      dplyr::group_by(
        solution_id,
        method,
        k,
        cluster
      ) |>
      dplyr::summarise(
        dplyr::across(
          where(is.numeric),
          ~ mean(
            .x,
            na.rm = TRUE
          )
        ),
        cluster_n = dplyr::n(),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        representation =
          representation_name,
        .before = 1
      )

    cluster_centroid_list[[centroid_index]] <-
      centroid_table

    centroid_index <-
      centroid_index + 1L
  }
}

cluster_centroids <- dplyr::bind_rows(
  cluster_centroid_list
)

# -----------------------------------------------------------------------
# 18. Prepare primary-representation metric data
# -----------------------------------------------------------------------

primary_metrics_plot_data <-
  cluster_metrics |>
  dplyr::filter(
    representation ==
      primary_representation_name
  ) |>
  dplyr::mutate(
    method_label = dplyr::recode(
      method,
      kmeans = "K-means",
      pam = "PAM",
      ward_d2 = "Ward hierarchical"
    )
  )

# -----------------------------------------------------------------------
# 19. Average silhouette comparison plot
# -----------------------------------------------------------------------

silhouette_comparison_plot <-
  ggplot2::ggplot(
    primary_metrics_plot_data,
    ggplot2::aes(
      x = k,
      y = average_silhouette,
      linetype = method_label,
      shape = method_label,
      group = method_label
    )
  ) +
  ggplot2::geom_line(
    linewidth = 0.8
  ) +
  ggplot2::geom_point(
    size = 2.6
  ) +
  ggplot2::scale_x_continuous(
    breaks = candidate_k
  ) +
  ggplot2::labs(
    title =
      "Average silhouette width by clustering solution",
    subtitle = paste0(
      "Primary representation: first ",
      PRIMARY_PCA_COMPONENTS,
      " principal components"
    ),
    x = "Number of clusters",
    y = "Average silhouette width",
    linetype = NULL,
    shape = NULL
  ) +
  ggplot2::theme(
    plot.title.position = "plot",
    legend.position = "bottom"
  )

ggplot2::ggsave(
  filename = here::here(
    "outputs",
    "figures",
    "cluster_average_silhouette_comparison.png"
  ),
  plot = silhouette_comparison_plot,
  width = 9,
  height = 6,
  units = "in",
  dpi = 300
)

# -----------------------------------------------------------------------
# 20. Calinski-Harabasz comparison plot
# -----------------------------------------------------------------------

calinski_harabasz_plot <-
  ggplot2::ggplot(
    primary_metrics_plot_data,
    ggplot2::aes(
      x = k,
      y = calinski_harabasz,
      linetype = method_label,
      shape = method_label,
      group = method_label
    )
  ) +
  ggplot2::geom_line(
    linewidth = 0.8
  ) +
  ggplot2::geom_point(
    size = 2.6
  ) +
  ggplot2::scale_x_continuous(
    breaks = candidate_k
  ) +
  ggplot2::labs(
    title =
      "Calinski-Harabasz index by clustering solution",
    subtitle =
      "Higher values indicate stronger between-cluster separation",
    x = "Number of clusters",
    y = "Calinski-Harabasz index",
    linetype = NULL,
    shape = NULL
  ) +
  ggplot2::theme(
    plot.title.position = "plot",
    legend.position = "bottom"
  )

ggplot2::ggsave(
  filename = here::here(
    "outputs",
    "figures",
    "cluster_calinski_harabasz_comparison.png"
  ),
  plot = calinski_harabasz_plot,
  width = 9,
  height = 6,
  units = "in",
  dpi = 300
)

# -----------------------------------------------------------------------
# 21. Dunn-index comparison plot
# -----------------------------------------------------------------------

dunn_plot <-
  ggplot2::ggplot(
    primary_metrics_plot_data,
    ggplot2::aes(
      x = k,
      y = dunn_index,
      linetype = method_label,
      shape = method_label,
      group = method_label
    )
  ) +
  ggplot2::geom_line(
    linewidth = 0.8
  ) +
  ggplot2::geom_point(
    size = 2.6
  ) +
  ggplot2::scale_x_continuous(
    breaks = candidate_k
  ) +
  ggplot2::labs(
    title =
      "Dunn index by clustering solution",
    subtitle =
      "Higher values indicate compact and separated clusters",
    x = "Number of clusters",
    y = "Dunn index",
    linetype = NULL,
    shape = NULL
  ) +
  ggplot2::theme(
    plot.title.position = "plot",
    legend.position = "bottom"
  )

ggplot2::ggsave(
  filename = here::here(
    "outputs",
    "figures",
    "cluster_dunn_index_comparison.png"
  ),
  plot = dunn_plot,
  width = 9,
  height = 6,
  units = "in",
  dpi = 300
)

# -----------------------------------------------------------------------
# 22. Within-cluster sum-of-squares plot
# -----------------------------------------------------------------------

wss_plot <-
  ggplot2::ggplot(
    primary_metrics_plot_data,
    ggplot2::aes(
      x = k,
      y = total_within_ss,
      linetype = method_label,
      shape = method_label,
      group = method_label
    )
  ) +
  ggplot2::geom_line(
    linewidth = 0.8
  ) +
  ggplot2::geom_point(
    size = 2.6
  ) +
  ggplot2::scale_x_continuous(
    breaks = candidate_k
  ) +
  ggplot2::labs(
    title =
      "Within-cluster sum of squares",
    subtitle = paste0(
      "Primary ",
      PRIMARY_PCA_COMPONENTS,
      "-component representation"
    ),
    x = "Number of clusters",
    y = "Total within-cluster sum of squares",
    linetype = NULL,
    shape = NULL
  ) +
  ggplot2::theme(
    plot.title.position = "plot",
    legend.position = "bottom"
  )

ggplot2::ggsave(
  filename = here::here(
    "outputs",
    "figures",
    "cluster_within_sum_squares.png"
  ),
  plot = wss_plot,
  width = 9,
  height = 6,
  units = "in",
  dpi = 300
)

# -----------------------------------------------------------------------
# 23. Ward hierarchical dendrogram
# -----------------------------------------------------------------------

primary_matrix <-
  representation_list[[primary_representation_name]]

primary_distance <- stats::dist(
  primary_matrix,
  method = "euclidean"
)

ward_model_primary <- stats::hclust(
  primary_distance,
  method = "ward.D2"
)

grDevices::png(
  filename = here::here(
    "outputs",
    "figures",
    "cluster_ward_dendrogram.png"
  ),
  width = 3600,
  height = 2600,
  res = 300
)

graphics::par(
  mar = c(
    10,
    4,
    4,
    2
  )
)

graphics::plot(
  ward_model_primary,
  labels = cluster_metadata$State,
  main = paste0(
    "Ward hierarchical clustering of States and Union Territories\n",
    "First ",
    PRIMARY_PCA_COMPONENTS,
    " principal components"
  ),
  xlab = "",
  sub = "",
  ylab = "Fusion height",
  hang = -1,
  cex = 0.65
)

stats::rect.hclust(
  ward_model_primary,
  k = recommended_k_internal
)

grDevices::dev.off()

# -----------------------------------------------------------------------
# 24. Extract leading primary solution
# -----------------------------------------------------------------------

leading_solution <-
  cluster_solution_list[[recommended_solution_id]]

leading_primary_assignments <-
  all_cluster_assignments |>
  dplyr::filter(
    solution_id ==
      recommended_solution_id
  ) |>
  dplyr::select(
    State,
    cluster
  )

# -----------------------------------------------------------------------
# 25. Plot leading solution in PC1-PC2 space
# -----------------------------------------------------------------------

primary_score_plot_data <-
  score_table |>
  dplyr::select(
    State,
    dplyr::any_of("Region"),
    PC1,
    PC2
  ) |>
  dplyr::left_join(
    leading_primary_assignments,
    by = "State"
  ) |>
  dplyr::mutate(
    cluster = factor(
      cluster
    )
  )

leading_cluster_plot <-
  ggplot2::ggplot(
    primary_score_plot_data,
    ggplot2::aes(
      x = PC1,
      y = PC2,
      shape = cluster,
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
    size = 3
  ) +
  ggrepel::geom_text_repel(
    size = 3,
    max.overlaps = Inf
  ) +
  ggplot2::labs(
    title =
      "Leading internally ranked cluster solution",
    subtitle = paste0(
      dplyr::recode(
        recommended_method_internal,
        kmeans = "K-means",
        pam = "PAM",
        ward_d2 = "Ward hierarchical"
      ),
      "; k = ",
      recommended_k_internal,
      "; clustering based on ",
      PRIMARY_PCA_COMPONENTS,
      " PCs"
    ),
    x = "Principal component 1",
    y = "Principal component 2",
    shape = "Cluster"
  ) +
  ggplot2::theme(
    plot.title.position = "plot",
    legend.position = "bottom"
  )

ggplot2::ggsave(
  filename = here::here(
    "outputs",
    "figures",
    "cluster_leading_solution_PC1_PC2.png"
  ),
  plot = leading_cluster_plot,
  width = 11,
  height = 8,
  units = "in",
  dpi = 300
)

# -----------------------------------------------------------------------
# 26. Silhouette plot for leading solution
# -----------------------------------------------------------------------

leading_silhouette <- cluster::silhouette(
  leading_solution$clusters,
  representation_distance_list[[primary_representation_name]]
)

silhouette_matrix <- as.data.frame(
  leading_silhouette
)

silhouette_matrix$observation_index <-
  as.integer(
    rownames(silhouette_matrix)
  )

silhouette_plot_data <-
  tibble::as_tibble(
    silhouette_matrix
  ) |>
  dplyr::mutate(
    State =
      names(
        leading_solution$clusters
      )[observation_index],
    cluster = factor(
      cluster
    ),
    State = factor(
      State,
      levels = State[order(sil_width)]
    )
  )

silhouette_plot <-
  ggplot2::ggplot(
    silhouette_plot_data,
    ggplot2::aes(
      x = sil_width,
      y = State,
      shape = cluster
    )
  ) +
  ggplot2::geom_vline(
    xintercept = 0,
    linetype = "dashed",
    linewidth = 0.5
  ) +
  ggplot2::geom_segment(
    ggplot2::aes(
      x = 0,
      xend = sil_width,
      yend = State
    ),
    linewidth = 0.8
  ) +
  ggplot2::geom_point(
    size = 2.2
  ) +
  ggplot2::labs(
    title =
      "Silhouette widths for the leading cluster solution",
    subtitle = paste0(
      "Average silhouette width = ",
      sprintf(
        "%.3f",
        mean(
          leading_silhouette[
            ,
            "sil_width"
          ]
        )
      )
    ),
    x = "Silhouette width",
    y = NULL,
    shape = "Cluster"
  ) +
  ggplot2::theme(
    plot.title.position = "plot",
    legend.position = "bottom",
    axis.text.y = ggplot2::element_text(
      size = 7
    )
  )

ggplot2::ggsave(
  filename = here::here(
    "outputs",
    "figures",
    "cluster_leading_solution_silhouette.png"
  ),
  plot = silhouette_plot,
  width = 9,
  height = 10,
  units = "in",
  dpi = 300
)

# -----------------------------------------------------------------------
# 27. Create wide cluster-assignment table
# -----------------------------------------------------------------------

cluster_assignments_wide <-
  all_cluster_assignments |>
  dplyr::mutate(
    assignment_column = paste0(
      representation,
      "__",
      method,
      "__k",
      k
    )
  ) |>
  dplyr::select(
    State,
    dplyr::any_of("Region"),
    assignment_column,
    cluster
  ) |>
  tidyr::pivot_wider(
    names_from = assignment_column,
    values_from = cluster,
    names_prefix = "Cluster__"
  )

# -----------------------------------------------------------------------
# 28. Export cluster-analysis outputs
# -----------------------------------------------------------------------

readr::write_csv(
  cluster_metrics,
  here::here(
    "outputs",
    "tables",
    "cluster_internal_validation_metrics.csv"
  )
)

readr::write_csv(
  cluster_failure_log,
  here::here(
    "outputs",
    "supplementary",
    "cluster_analysis_failure_log.csv"
  )
)

readr::write_csv(
  cluster_metrics_ranked,
  here::here(
    "outputs",
    "tables",
    "cluster_internal_validation_ranked.csv"
  )
)

readr::write_csv(
  best_solution_by_representation,
  here::here(
    "outputs",
    "tables",
    "cluster_best_solution_by_representation.csv"
  )
)

readr::write_csv(
  primary_candidate_table,
  here::here(
    "outputs",
    "tables",
    "cluster_primary_candidate_ranking.csv"
  )
)

readr::write_csv(
  primary_method_metrics,
  here::here(
    "outputs",
    "tables",
    "cluster_primary_method_metrics.csv"
  )
)

readr::write_csv(
  all_cluster_assignments,
  here::here(
    "outputs",
    "clusters",
    "all_cluster_assignments_long.csv"
  )
)

readr::write_csv(
  cluster_assignments_wide,
  here::here(
    "outputs",
    "clusters",
    "all_cluster_assignments_wide.csv"
  )
)

readr::write_csv(
  cluster_size_table,
  here::here(
    "outputs",
    "tables",
    "cluster_size_distribution.csv"
  )
)

readr::write_csv(
  cluster_centroids,
  here::here(
    "outputs",
    "supplementary",
    "cluster_centroids_all_solutions.csv"
  )
)

readr::write_csv(
  primary_score_plot_data,
  here::here(
    "outputs",
    "clusters",
    "leading_primary_cluster_assignments.csv"
  )
)

readr::write_csv(
  silhouette_plot_data |>
    dplyr::select(
      State,
      cluster,
      neighbor,
      sil_width
    ),
  here::here(
    "outputs",
    "tables",
    "leading_primary_solution_silhouette_values.csv"
  )
)

# -----------------------------------------------------------------------
# 29. Create cluster-analysis summary
# -----------------------------------------------------------------------

cluster_analysis_summary <- c(
  "NFHS-6 CLUSTER-ANALYSIS SUMMARY",
  "===============================",
  "",
  paste(
    "Date:",
    Sys.Date()
  ),
  paste(
    "Geographic units analysed:",
    n_units
  ),
  paste(
    "Primary representation:",
    PRIMARY_PCA_COMPONENTS,
    "principal components"
  ),
  paste(
    "Sensitivity PCA representations:",
    if (
      length(valid_sensitivity_pc_counts) > 0L
    ) {
      paste(
        valid_sensitivity_pc_counts,
        collapse = ", "
      )
    } else {
      "None"
    }
  ),
  paste(
    "Additional sensitivity representation:",
    "all 30 standardized indicators"
  ),
  paste(
    "Candidate cluster range:",
    paste(
      range(candidate_k),
      collapse = " to "
    )
  ),
  paste(
    "Algorithms compared:",
    paste(
      allowed_cluster_methods,
      collapse = ", "
    )
  ),
  "",
  "LEADING INTERNAL-INDEX SOLUTION",
  "-------------------------------",
  paste(
    "Representation:",
    primary_representation_name
  ),
  paste(
    "Method:",
    recommended_method_internal
  ),
  paste(
    "Number of clusters:",
    recommended_k_internal
  ),
  paste(
    "Average silhouette:",
    round(
      best_primary_candidate$
        average_silhouette[[1]],
      3
    )
  ),
  paste(
    "Calinski-Harabasz index:",
    round(
      best_primary_candidate$
        calinski_harabasz[[1]],
      3
    )
  ),
  paste(
    "Dunn index:",
    round(
      best_primary_candidate$
        dunn_index[[1]],
      3
    )
  ),
  paste(
    "Negative silhouette observations:",
    best_primary_candidate$
      negative_silhouette_n[[1]]
  ),
  paste(
    "Minimum cluster size:",
    best_primary_candidate$
      minimum_cluster_size[[1]]
  ),
  paste(
    "Maximum cluster size:",
    best_primary_candidate$
      maximum_cluster_size[[1]]
  ),
  "",
  "IMPORTANT INTERPRETATION NOTE",
  "-----------------------------",
  paste(
    "The leading solution is based on internal clustering indices.",
    "It should not be considered final until bootstrap stability,",
    "agreement across algorithms and representations, substantive",
    "interpretability, and geographic coherence have been reviewed."
  )
)

readr::write_lines(
  cluster_analysis_summary,
  here::here(
    "outputs",
    "tables",
    "cluster_analysis_summary.txt"
  )
)

# -----------------------------------------------------------------------
# 30. Save clustering object
# -----------------------------------------------------------------------

analysis_end_time <- Sys.time()
analysis_runtime_seconds <- as.numeric(
  difftime(analysis_end_time, analysis_start_time, units = "secs")
)

key_packages <- c(
  "dplyr", "tidyr", "purrr", "tibble", "ggplot2",
  "cluster", "ggrepel", "readr", "here"
)

package_versions <- stats::setNames(
  vapply(
    key_packages,
    function(package_name) {
      if (requireNamespace(package_name, quietly = TRUE)) {
        as.character(utils::packageVersion(package_name))
      } else {
        NA_character_
      }
    },
    character(1)
  ),
  key_packages
)

cluster_analysis_object <- list(
  analysis_date = Sys.Date(),
  analysis_start_time = analysis_start_time,
  analysis_end_time = analysis_end_time,
  analysis_runtime_seconds = analysis_runtime_seconds,
  r_version = R.version.string,
  package_versions = package_versions,
  random_seed = CLUSTER_SEED,
  number_of_units = n_units,
  cluster_metadata = cluster_metadata,
  candidate_k = candidate_k,
  primary_cluster_method = PRIMARY_CLUSTER_METHOD,
  primary_cluster_k = PRIMARY_CLUSTER_K,
  clustering_methods = allowed_cluster_methods,
  primary_representation =
    primary_representation_name,
  sensitivity_representations =
    setdiff(
      names(representation_list),
      primary_representation_name
    ),
  representation_list =
    representation_list,
  representation_distances =
    representation_distance_list,
  cluster_solutions =
    cluster_solution_list,
  cluster_metrics =
    cluster_metrics,
  cluster_metrics_ranked =
    cluster_metrics_ranked,
  best_solution_by_representation =
    best_solution_by_representation,
  primary_candidate_table =
    primary_candidate_table,
  recommended_solution_id =
    recommended_solution_id,
  recommended_method_internal =
    recommended_method_internal,
  recommended_k_internal =
    recommended_k_internal,
  predefined_primary_solution_id =
    predefined_primary_solution_id,
  predefined_primary_solution =
    predefined_primary_solution,
  all_cluster_assignments =
    all_cluster_assignments,
  cluster_assignments_wide =
    cluster_assignments_wide,
  cluster_size_table =
    cluster_size_table,
  cluster_centroids =
    cluster_centroids,
  cluster_failure_log =
    cluster_failure_log,
  leading_primary_assignments =
    primary_score_plot_data,
  leading_primary_silhouette =
    leading_silhouette,
  ward_hierarchical_model =
    ward_model_primary,
  final_solution_confirmed = FALSE,
  final_method = NULL,
  final_k = NULL,
  final_solution_id = NULL
)

saveRDS(
  cluster_analysis_object,
  here::here(
    "data",
    "processed",
    "cluster_analysis.rds"
  )
)

# -----------------------------------------------------------------------
# 31. Completion message
# -----------------------------------------------------------------------

message(
  "Cluster analysis complete in ",
  round(analysis_runtime_seconds, 1),
  " seconds."
)

message(
  "Leading internal-index solution: ",
  recommended_method_internal,
  ", k = ",
  recommended_k_internal
)

message("Review these outputs:")

message(
  "  outputs/tables/",
  "cluster_primary_candidate_ranking.csv"
)

message(
  "  outputs/tables/",
  "cluster_internal_validation_ranked.csv"
)

message(
  "  outputs/tables/",
  "cluster_size_distribution.csv"
)

message(
  "  outputs/clusters/",
  "leading_primary_cluster_assignments.csv"
)

message(
  "  outputs/figures/",
  "cluster_average_silhouette_comparison.png"
)

message(
  "  outputs/figures/",
  "cluster_calinski_harabasz_comparison.png"
)

message(
  "  outputs/figures/",
  "cluster_dunn_index_comparison.png"
)

message(
  "  outputs/figures/",
  "cluster_ward_dendrogram.png"
)

message(
  "  outputs/figures/",
  "cluster_leading_solution_PC1_PC2.png"
)

message(
  "  outputs/figures/",
  "cluster_leading_solution_silhouette.png"
)

message(
  "Do not label or finalize clusters until stability analysis ",
  "and substantive characterization have been completed."
)
