
# ======================================================================
# 09A_pca2_sensitivity.R
# NFHS-6 Health Transition Study
# Sensitivity analysis: PCA2 versus primary PCA3 solution
# ======================================================================

# 1. Required packages -------------------------------------------------

library(cluster)
library(mclust)

# 2. Load saved analytical objects -------------------------------------

pca_obj <- readRDS(
  "data/processed/dimension_reduction.rds"
)

cluster_obj <- readRDS(
  "data/processed/cluster_analysis.rds"
)

# 3. Identify the primary clustering solution --------------------------

primary_id <- "PCA_3PC__kmeans__k3"

stopifnot(
  primary_id %in% names(cluster_obj$cluster_solutions)
)

primary_solution <- cluster_obj$cluster_solutions[[primary_id]]

primary_clusters <- primary_solution$clusters

# 4. Retrieve the original PCA representation --------------------------

pca3_matrix <- cluster_obj$representation_list[["PCA_3PC"]]

pca2_matrix <- pca3_matrix[
  , c("PC1", "PC2"),
  drop = FALSE
]

# Confirm dimensions and geographical alignment

stopifnot(
  nrow(pca2_matrix) == 35L,
  ncol(pca2_matrix) == 2L,
  length(primary_clusters) == 35L,
  length(unique(primary_clusters)) == 3L,
  !anyNA(pca2_matrix),
  !anyNA(primary_clusters),
  !anyDuplicated(rownames(pca2_matrix)),
  identical(
    rownames(pca2_matrix),
    names(primary_clusters)
  )
)

# 5. Retrieve the original solution-specific random seed ---------------

primary_seed <- cluster_obj$cluster_metrics$random_seed[
  cluster_obj$cluster_metrics$solution_id == primary_id
]

stopifnot(
  length(primary_seed) == 1L,
  !is.na(primary_seed)
)

# 6. Fit the two-component k-means solution ----------------------------

set.seed(primary_seed)

pca2_model <- stats::kmeans(
  x = pca2_matrix,
  centers = 3,
  nstart = 100,
  iter.max = 1000,
  algorithm = "Hartigan-Wong"
)

pca2_clusters <- pca2_model$cluster

stopifnot(
  length(unique(pca2_clusters)) == 3L,
  identical(
    names(pca2_clusters),
    names(primary_clusters)
  )
)

# 7. Calculate adjusted Rand index -------------------------------------

ari_pca2 <- mclust::adjustedRandIndex(
  primary_clusters,
  pca2_clusters
)

# 8. Cross-tabulate cluster membership ---------------------------------

membership_table <- table(
  PCA3 = primary_clusters,
  PCA2 = pca2_clusters
)

# 9. Align cluster labels ----------------------------------------------
# Evaluate all six possible label permutations.
# Select the mapping that maximises membership agreement.

permutations <- rbind(
  c(1, 2, 3),
  c(1, 3, 2),
  c(2, 1, 3),
  c(2, 3, 1),
  c(3, 1, 2),
  c(3, 2, 1)
)

agreement <- apply(
  permutations,
  1,
  function(mapping) {
    sum(
      mapping[as.integer(pca2_clusters)] ==
        primary_clusters
    )
  }
)

best_mapping <- permutations[
  which.max(agreement),
]

pca2_aligned <- best_mapping[
  as.integer(pca2_clusters)
]

names(pca2_aligned) <- names(pca2_clusters)

# 10. State-level comparison ------------------------------------------

cluster_labels <- c(
  "Behavioural Risk Transition",
  "Undernutrition Transition",
  "Advanced Health Transition"
)

membership_comparison <- data.frame(
  State = names(primary_clusters),
  PCA3_cluster = as.integer(primary_clusters),
  PCA2_cluster_original = as.integer(pca2_clusters),
  PCA2_cluster_aligned = pca2_aligned,
  PCA3_profile = cluster_labels[primary_clusters],
  PCA2_matched_profile = cluster_labels[pca2_aligned],
  Membership_changed =
    primary_clusters != pca2_aligned
)

changed_states <- membership_comparison[
  membership_comparison$Membership_changed,
]

exact_agreement <- mean(
  primary_clusters == pca2_aligned
)

aligned_table <- table(
  PCA3 = primary_clusters,
  PCA2_aligned = pca2_aligned
)

# 11. Internal validation metrics -------------------------------------

calculate_metrics <- function(x, membership) {

  d <- stats::dist(x, method = "euclidean")

  sil <- cluster::silhouette(
    as.integer(membership),
    d
  )

  n <- nrow(x)
  k <- length(unique(membership))

  total_ss <- sum(
    sweep(x, 2, colMeans(x), "-")^2
  )

  within_ss <- sum(
    vapply(
      sort(unique(membership)),
      function(g) {
        xg <- x[membership == g, , drop = FALSE]

        sum(
          sweep(xg, 2, colMeans(xg), "-")^2
        )
      },
      numeric(1)
    )
  )

  between_ss <- total_ss - within_ss

  ch_index <- (
    between_ss / (k - 1)
  ) / (
    within_ss / (n - k)
  )

  distance_matrix <- as.matrix(d)

  same_cluster <- outer(
    membership,
    membership,
    FUN = "=="
  )

  dunn_index <- min(
    distance_matrix[!same_cluster]
  ) / max(
    distance_matrix[same_cluster]
  )

  sizes <- table(membership)

  data.frame(
    Average_silhouette = mean(sil[, 3]),
    Calinski_Harabasz = ch_index,
    Dunn_index = dunn_index,
    Negative_silhouette_pct =
      100 * mean(sil[, 3] < 0),
    Minimum_cluster_size = min(sizes),
    Maximum_cluster_size = max(sizes),
    Cluster_size_ratio = max(sizes) / min(sizes)
  )
}

metrics_pca3 <- calculate_metrics(
  pca3_matrix,
  primary_clusters
)

metrics_pca2 <- calculate_metrics(
  pca2_matrix,
  pca2_clusters
)

# 12. Variance explained ----------------------------------------------

variance_pct <- 100 *
  pca_obj$pca_model$sdev^2 /
  sum(pca_obj$pca_model$sdev^2)

# 13. Prepare comparison summary --------------------------------------

comparison_summary <- rbind(
  data.frame(
    Representation = "PCA3",
    Components = 3,
    Variance_explained_pct = sum(variance_pct[1:3]),
    ARI_vs_primary = 1,
    Exact_agreement_pct = 100,
    States_changed = 0,
    metrics_pca3
  ),
  data.frame(
    Representation = "PCA2",
    Components = 2,
    Variance_explained_pct = sum(variance_pct[1:2]),
    ARI_vs_primary = ari_pca2,
    Exact_agreement_pct = 100 * exact_agreement,
    States_changed = nrow(changed_states),
    metrics_pca2
  )
)

# 14. Cluster size comparison -----------------------------------------

cluster_size_comparison <- data.frame(
  Cluster = 1:3,
  Primary_profile = cluster_labels,
  PCA3_n = as.integer(
    table(factor(primary_clusters, levels = 1:3))
  ),
  PCA2_n = as.integer(
    table(factor(pca2_aligned, levels = 1:3))
  )
)

# 15. Export outputs to a separate directory ---------------------------

output_dir <- "outputs/pca2_sensitivity"

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

write.csv(
  comparison_summary,
  file.path(output_dir, "pca2_sensitivity_summary.csv"),
  row.names = FALSE
)

write.csv(
  membership_comparison,
  file.path(output_dir, "pca2_membership_comparison.csv"),
  row.names = FALSE
)

write.csv(
  changed_states,
  file.path(output_dir, "pca2_changed_states.csv"),
  row.names = FALSE
)

write.csv(
  cluster_size_comparison,
  file.path(output_dir, "pca2_cluster_sizes.csv"),
  row.names = FALSE
)

write.csv(
  as.data.frame.matrix(aligned_table),
  file.path(output_dir, "pca2_membership_crosstab.csv")
)

# Save complete sensitivity analysis object

saveRDS(
  list(
    analysis_date = Sys.Date(),
    primary_solution_id = primary_id,
    random_seed = primary_seed,
    pca2_model = pca2_model,
    ari = ari_pca2,
    exact_agreement = exact_agreement,
    label_mapping = best_mapping,
    label_mapping_ties = sum(
      agreement == max(agreement)
    ),
    summary = comparison_summary,
    membership = membership_comparison,
    changed_states = changed_states,
    cluster_sizes = cluster_size_comparison,
    crosstab = aligned_table,
    session_info = sessionInfo()
  ),
  file.path(output_dir, "pca2_sensitivity.rds")
)

# 16. Display results --------------------------------------------------

cat("\n========================================\n")
cat("PCA2 SENSITIVITY ANALYSIS\n")
cat("========================================\n")

cat("\nPrimary solution:", primary_id, "\n")
cat("Random seed:", primary_seed, "\n")

cat("\nAdjusted Rand index:",
    round(ari_pca2, 4), "\n")

cat("Exact membership agreement:",
    round(100 * exact_agreement, 2), "%\n")

cat("States changing membership:",
    nrow(changed_states), "of 35\n")

cat("\nOptimal label mappings:",
    sum(agreement == max(agreement)), "\n")

cat("\n--- Comparison summary ---\n")
print(comparison_summary, row.names = FALSE)

cat("\n--- Cluster size comparison ---\n")
print(cluster_size_comparison, row.names = FALSE)

cat("\n--- Original cross-tabulation ---\n")
print(membership_table)

cat("\n--- Aligned cross-tabulation ---\n")
print(aligned_table)

cat("\n--- States changing membership ---\n")
print(changed_states, row.names = FALSE)

cat("\nOutputs saved to:", output_dir, "\n")
cat("Primary analytical outputs remain unchanged.\n")
