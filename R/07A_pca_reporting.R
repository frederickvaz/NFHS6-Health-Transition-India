# Reporting-only supplement; run from project root after 07 and 08.
# Does not refit PCA or overwrite original analytical outputs.
pca_report <- local({
  p <- readRDS('data/processed/dimension_reduction.rds')
  s <- read.csv('outputs/pca2_sensitivity/pca2_sensitivity_summary.csv')
  stopifnot(p$number_of_units == 35, p$number_of_variables == 30,
            p$parallel_analysis_result$ncomp == 2,
            p$recommended_components == 2,
            sum(s$Representation == 'PCA3') == 1)
  a <- p$parallel_analysis_table
  stopifnot(all(c('component','observed_eigenvalue','simulated_eigenvalue','retain_parallel') %in% names(a)))
  names(a)[names(a)=='simulated_eigenvalue'] <- 'mean_simulated_eigenvalue'
  names(a)[names(a)=='retain_parallel'] <- 'observed_exceeds_mean'
  stopifnot(identical(as.integer(which(a$observed_exceeds_mean)), 1:3))
  v <- 100 * p$pca_model$sdev^2 / sum(p$pca_model$sdev^2)
  stopifnot(isTRUE(all.equal(sum(v[1:3]), s$Variance_explained_pct[s$Representation=='PCA3'])))
  summary <- data.frame(
    Criterion=c('Parallel analysis: mean simulated eigenvalues',
                'Parallel analysis: saved quantile-based recommendation',
                'Primary clustering representation'),
    Components=c(3L, as.integer(p$parallel_analysis_result$ncomp), 3L),
    Variance_explained_pct=c(sum(v[1:3]),sum(v[1:2]),sum(v[1:3])))
  out <- 'outputs/pca_reporting'
  dir.create(out, recursive=TRUE, showWarnings=FALSE)
  write.csv(a, file.path(out,'parallel_analysis_mean_comparison.csv'), row.names=FALSE)
  write.csv(summary, file.path(out,'pca_retention_summary.csv'), row.names=FALSE)
  g <- ggplot2::ggplot(a, ggplot2::aes(x=component)) +
    ggplot2::geom_line(ggplot2::aes(y=observed_eigenvalue, linetype='Observed')) +
    ggplot2::geom_line(ggplot2::aes(y=mean_simulated_eigenvalue, linetype='Mean simulated')) +
    ggplot2::geom_vline(xintercept=2, linetype='dotted') +
    ggplot2::labs(x='Principal component', y='Eigenvalue', linetype=NULL,
      title='Parallel analysis: observed and mean simulated eigenvalues',
      subtitle='Mean criterion: 3; saved quantile recommendation: 2; primary clustering: 3',
      caption='Dotted line marks the saved recommendation, not a quantile eigenvalue curve.') +
    ggplot2::theme_bw(base_size=11) + ggplot2::theme(legend.position='bottom')
  ggplot2::ggsave(file.path(out,'pca_parallel_analysis_clarified.png'),g,width=10,height=5,dpi=300)
  writeLines(c('Reporting-only correction.',
    'The original script defaults to 1000 simulations and quantile 0.95; historical overrides cannot be ruled out from the saved call alone.',
    'The saved comparison uses pc.sim; the quantile reference curve is not reconstructed.',
    'Original PCA recommendation and analytical objects are unchanged.'),file.path(out,'reporting_notes.txt'))
  print(summary,row.names=FALSE)
  invisible(summary)
})
