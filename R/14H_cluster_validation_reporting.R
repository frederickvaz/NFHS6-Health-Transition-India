# R/14H_cluster_validation_reporting.R
# Reporting only: does not modify analytical outputs.
source(here::here('R', '00_config.R'))
source(here::here('R', '00_indicator_dictionary.R'))
library(dplyr)
library(readr)
source_dir <- here::here('outputs', 'tables')
output_dir <- here::here('outputs', 'manuscript', 'supplementary', 'tables')
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
read_validation <- function(stem) {
  path <- file.path(source_dir, paste0('cluster_validation_', stem, '.csv'))
  stopifnot(file.exists(path))
  read_csv(path, show_col_types = FALSE)
}
b <- read_validation('primary_bootstrap_jaccard') |> arrange(cluster)
a <- read_validation('algorithm_agreement') |> filter(!is_primary_solution)
r <- read_validation('representation_agreement') |> filter(!is_primary_solution)
d <- read_validation('decision_framework')
stopifnot(nrow(b) == 3L, all(b$cluster == 1:3),
          nrow(a) == 2L, setequal(a$comparison_method, c('pam','ward_d2')),
          nrow(r) == 3L, setequal(r$comparison_representation, c('PCA_5PC','PCA_7PC','All_30_Indicators')),
          all(c(a$reference_solution_id,r$reference_solution_id) == 'PCA_3PC__kmeans__k3'),
          all(c(a$unmatched_observations_n,r$unmatched_observations_n) == 0),
          all(c(a$equal_observed_cluster_count,r$equal_observed_cluster_count)),
          nrow(d) == 6L, all(d$comparison_rule == '>='),
          all(d$favourable == (d$observed_value >= d$suggested_threshold)))
expected <- c('Mean bootstrap Jaccard','Minimum bootstrap Jaccard',
 'Mean ARI across alternative algorithms','Mean ARI across alternative representations',
 'Average silhouette width','States/UTs with membership consistency at least 75%')
stopifnot(setequal(d$criterion, expected))
d <- d[match(expected,d$criterion), ]
stopifnot(isTRUE(all.equal(d$observed_value[1:4], c(mean(b$bootstrap_jaccard),min(b$bootstrap_jaccard),mean(a$adjusted_rand_index),mean(r$adjusted_rand_index)), tolerance=1e-8)),
          all(!is.na(d$favourable)))
# Check the corrected saved validation object; derive the support statement.
validation_report <- readRDS(here::here('data','processed','cluster_validation.rds'))
criteria_met <- sum(d$favourable)
criteria_total <- nrow(d)
stopifnot(
  criteria_met == validation_report$favourable_criteria_n,
  criteria_total == validation_report$total_criteria_n,
  isTRUE(all.equal(mclust::adjustedRandIndex(
    validation_report$primary_clusters,
    validation_report$primary_bootstrap_result$partition
  ), 1)),
  isTRUE(all.equal(b$bootstrap_jaccard,
    validation_report$primary_cluster_jaccard$bootstrap_jaccard, tolerance=1e-8))
)
support_label <- tolower(validation_report$validation_support_level)
labels <- unname(cluster_name_map[as.character(b$cluster)])
stopifnot(length(labels)==3L, !anyNA(labels), !anyDuplicated(labels))
s8a <- b |> transmute(`Health-transition cluster` = labels,
 `Mean Jaccard` = sprintf('%.3f', bootstrap_jaccard),
 `Dissolved (n)` = dissolved_count, `Recovered (n)` = recovered_count,
 Interpretation = stability_interpretation)
s8b <- bind_rows(
 a |> transmute(`Comparison type`='Algorithm', Comparison=recode(comparison_method, pam='PAM, three PCs', ward_d2='Ward hierarchical clustering, three PCs'), ARI=adjusted_rand_index, Agreement=exact_membership_agreement_percent),
 r |> transmute(`Comparison type`='Data representation', Comparison=recode(comparison_representation, PCA_5PC='K-means, five PCs', PCA_7PC='K-means, seven PCs', All_30_Indicators='K-means, all 30 standardised indicators'), ARI=adjusted_rand_index, Agreement=exact_membership_agreement_percent)
) |> mutate(ARI=sprintf('%.3f',ARI), `Exact agreement (%)`=sprintf('%.1f',Agreement)) |> select(-Agreement)
s8c <- d |> transmute(Criterion=criterion,
 Observed=if_else(criterion==expected[6],sprintf('%.1f%%',100*observed_value),sprintf('%.3f',observed_value)),
 Threshold=if_else(criterion==expected[6],sprintf('≥%.1f%%',100*suggested_threshold),sprintf('≥%.3f',suggested_threshold)),
 Met=if_else(favourable,'Yes','No'))
write_excel_csv(s8a,file.path(output_dir,'Supplementary_Table_S8A_bootstrap_stability.csv'))
write_excel_csv(s8b,file.path(output_dir,'Supplementary_Table_S8B_sensitivity_agreement.csv'))
write_excel_csv(s8c,file.path(output_dir,'Supplementary_Table_S8C_validation_framework.csv'))
notes <- c('S8A: Bootstrap stability based on 1000 replicates. The bootstrap reference partition matched the saved primary solution after cluster-label alignment. Dissolution and recovery counts are not complementary.',
'S8B: Reference solution: k-means with three principal components and three clusters. ARI = adjusted Rand index; PC = principal component; PAM = partitioning around medoids. The additional two-PC sensitivity analysis is reported separately in Table S7.',
sprintf('S8C: Thresholds evaluated using unrounded values. %d of %d criteria met: %s under the original validation framework.', criteria_met, criteria_total, support_label))
writeLines(enc2utf8(notes),file.path(output_dir,'Supplementary_Table_S8_notes.txt'),useBytes=TRUE)
print(s8a, width=Inf); print(s8b,width=Inf); print(s8c,width=Inf)
message(sprintf('14H completed: %d of %d criteria met (%s). Outputs: %s', criteria_met, criteria_total, support_label, output_dir))
