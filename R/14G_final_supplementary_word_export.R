# R/14G_final_supplementary_word_export.R
# Reporting only; run from project root after 14A, 14B, 07A, 14E, 14F, 14H.
required <- c("officer", "flextable", "readr", "dplyr", "tibble", "png", "mclust")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly=TRUE)]
if(length(missing)) stop("Install: ", paste(missing, collapse=", "))
root <- "outputs/manuscript/supplementary"
td <- file.path(root,"tables")
fd <- file.path(root,"figures")
out <- file.path(root,"Supplementary_appendix_final.docx")
read_required_csv <- function(path) {
  if (!file.exists(path)) {
    stop(
      "Required file not found:\n",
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
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  invisible(TRUE)
}

format_numeric_columns <- function(
    ft,
    data
) {
  three_decimal_columns <- intersect(
    c(
      "PC1",
      "PC2",
      "PC3",
      "η²",
      "Average silhouette",
      "Calinski–Harabasz index",
      "Dunn index",
      grep(
        "^Cluster [0-9]+:",
        names(data),
        value = TRUE
      )
    ),
    names(data)
  )

  two_decimal_columns <- intersect(
    c(
      "Cluster-size ratio",
      "Composite rank score"
    ),
    names(data)
  )

  one_decimal_columns <- intersect(
    "Negative silhouette (%)",
    names(data)
  )

  if (length(three_decimal_columns) > 0L) {
    ft <- flextable::colformat_num(
      ft,
      j = three_decimal_columns,
      digits = 3,
      na_str = ""
    )
  }

  if (length(two_decimal_columns) > 0L) {
    ft <- flextable::colformat_num(
      ft,
      j = two_decimal_columns,
      digits = 2,
      na_str = ""
    )
  }

  if (length(one_decimal_columns) > 0L) {
    ft <- flextable::colformat_num(
      ft,
      j = one_decimal_columns,
      digits = 1,
      na_str = ""
    )
  }

  ft
}

align_columns <- function(
    ft,
    data
) {
  numeric_columns <- names(data)[
    vapply(
      data,
      is.numeric,
      logical(1)
    )
  ]

  centred_text_columns <- intersect(
    c(
      "Cluster",
      "Higher value indicates",
      "Dominant principal component",
      "Selected solution",
      "Effect-size interpretation", "Mean Jaccard", "Dissolved (n)",
      "Recovered (n)", "ARI", "Exact agreement (%)", "Observed",
      "Threshold", "Met", "PCA3 (primary)", "PCA2"
    ),
    names(data)
  )

  centred_columns <- unique(
    c(
      numeric_columns,
      centred_text_columns
    )
  )

  if (length(centred_columns) > 0L) {
    ft <- flextable::align(
      ft,
      j = centred_columns,
      align = "center",
      part = "all"
    )
  }

  left_columns <- setdiff(
    names(data),
    centred_columns
  )

  if (length(left_columns) > 0L) {
    ft <- flextable::align(
      ft,
      j = left_columns,
      align = "left",
      part = "all"
    )
  }

  ft
}

apply_column_widths <- function(
    ft,
    data,
    table_id
) {
  width_rules <- list(
    S1 = c(
      "Cluster" = 0.60,
      "Cluster name" = 2.10,
      "Number of States/UTs" = 1.15,
      "State/Union Territory" = 3.20
    ),
    S2 = c(
      "Domain" = 1.30,
      "Higher value indicates" = 1.70,
      "Indicator" = 3.30,
      "PC1" = 0.55,
      "PC2" = 0.55,
      "PC3" = 0.55,
      "Dominant principal component" = 1.20
    ),
    S3 = c(
      "Domain" = 1.25,
      "Higher value indicates" = 1.65,
      "Indicator" = 2.90
    ),
    S4 = c(
      "Number of clusters (k)" = 0.75,
      "Average silhouette" = 0.85,
      "Calinski–Harabasz index" = 1.00,
      "Dunn index" = 0.70,
      "Negative silhouette (%)" = 0.90,
      "Minimum cluster size" = 0.80,
      "Maximum cluster size" = 0.80,
      "Cluster-size ratio" = 0.75,
      "Composite rank score" = 0.80,
      "Selected solution" = 0.75
    ),
    S5 = c(
      "Rank" = 0.45,
      "Domain" = 1.25,
      "Indicator" = 3.00,
      "Higher value indicates" = 1.70,
      "State/UT observations analysed (n)" = 1.10,
      "η²" = 0.55,
      "Effect-size interpretation" = 1.15
    )
  )

  ft <- flextable::autofit(ft)

  rules <- width_rules[[table_id]]

  if (!is.null(rules)) {
    applicable_columns <- intersect(
      names(rules),
      names(data)
    )

    for (column_name in applicable_columns) {
      ft <- flextable::width(
        ft,
        j = column_name,
        width = unname(rules[column_name])
      )
    }
  }

  if (table_id == "S3") {
    cluster_columns <- grep(
      "^Cluster [0-9]+:",
      names(data),
      value = TRUE
    )

    if (length(cluster_columns) > 0L) {
      ft <- flextable::width(
        ft,
        j = cluster_columns,
        width = 1.15
      )
    }
  }

  ft
}

make_publication_table <- function(
    data,
    table_id
) {
  ft <- flextable::flextable(data) |>
    flextable::theme_booktabs() |>
    flextable::font(
      fontname = "Arial",
      part = "all"
    ) |>
    flextable::fontsize(
      size = 8,
      part = "header"
    ) |>
    flextable::fontsize(
      size = 7.5,
      part = "body"
    ) |>
    flextable::bold(
      bold = TRUE,
      part = "header"
    ) |>
    flextable::bg(
      bg = "#D9E1F2",
      part = "header"
    ) |>
    flextable::valign(
      valign = "top",
      part = "all"
    ) |>
    flextable::padding(
      padding.top = 2,
      padding.bottom = 2,
      padding.left = 3,
      padding.right = 3,
      part = "all"
    ) |>
    flextable::set_table_properties(
      layout = "fixed",
      align = "left",
      width = 1,
      opts_word = list(split = FALSE, repeat_headers = TRUE)
    )

  # Allow long tables to paginate; keep headers with the first body row.
  # init=TRUE keeps all rows together and can orphan the table title.
  ft <- flextable::paginate(
    ft,
    init = FALSE,
    hdr_ftr = TRUE
  )

  ft <- format_numeric_columns(
    ft,
    data
  )

  ft <- align_columns(
    ft,
    data
  )

  # Highlight the selected k = 3 solution in Supplementary Table S4.
  if (
    table_id == "S4" &&
    "Number of clusters (k)" %in% names(data)
  ) {
    selected_rows <- which(
      data[["Number of clusters (k)"]] == 3
    )

    if (length(selected_rows) > 0L) {
      ft <- ft |>
        flextable::bg(
          i = selected_rows,
          bg = "#E7E6E6",
          part = "body"
        ) |>
        flextable::bold(
          i = selected_rows,
          bold = TRUE,
          part = "body"
        )
    }
  }

  ft <- apply_column_widths(
    ft,
    data,
    table_id
  )

  ft
}


files <- c(S1="complete_membership", S2="complete_PCA_loadings",
 S3="standardized_cluster_centroids", S4="cluster_validation_statistics",
 S5="indicator_discrimination")
paths <- setNames(file.path(td,paste0("Supplementary_Table_",names(files),"_",files,".csv")),names(files))
paths <- c(paths,S6="outputs/indicator_documentation/Table_S6_indicator_selection.csv",
 S7A="outputs/pca2_publication/Table_S7A_pca2_comparison.csv",
 S7B="outputs/pca2_publication/Table_S7B_membership_changes.csv")
paths <- c(paths,
 S8A=file.path(td,"Supplementary_Table_S8A_bootstrap_stability.csv"),
 S8B=file.path(td,"Supplementary_Table_S8B_sensitivity_agreement.csv"),
 S8C=file.path(td,"Supplementary_Table_S8C_validation_framework.csv"))
figs <- c(S1A=file.path(fd,"Supplementary_Figure_S1_scree_plot.png"),
 S1B="outputs/pca_reporting/pca_parallel_analysis_clarified.png",
 S2=file.path(fd,"Supplementary_Figure_S2_cluster_profile_heatmap.png"),
 S3=file.path(fd,"Supplementary_Figure_S3_indicator_correlation_matrix.png"),
 S4=file.path(fd,"Supplementary_Figure_S4_cluster_validation.png"),
 S5="outputs/pca2_publication/Figure_S5_pca2_alluvial.png")
meta_path <- file.path(td,"Supplementary_Table_metadata.csv")
needed <- c(paths,figs,meta_path)
if(any(!file.exists(needed))) stop("Missing inputs:\n",paste(needed[!file.exists(needed)],collapse="\n"))
meta <- read_required_csv(meta_path)
stopifnot(!anyDuplicated(meta$table_id), all(names(files) %in% meta$table_id))
# Preserve source CSVs. Format only the in-memory copies.
tables <- lapply(paths,read_required_csv)
# The archived S4 omitted k=6. Stop rather than silently publish an incomplete table.
if(!setequal(tables$S4[["Number of clusters (k)"]],2:6)) {
  stop("Table S4 must include k=2 through 6. Regenerate/correct S4 from the current candidate metrics before export.")
}
stopifnot(nrow(tables$S6)==30,nrow(tables$S7B)==6)
tables$S6 <- tables$S6[,setdiff(names(tables$S6),c("Variability assessment","Decision"))]
tables$S6[["Correlated indicators"]][is.na(tables$S6[["Correlated indicators"]])] <- "—"
tables$S7A <- readr::read_csv(paths[["S7A"]],col_types=readr::cols(.default=readr::col_character()))
for (id in c("S8A", "S8B", "S8C")) {
 tables[[id]] <- readr::read_csv(paths[[id]], col_types=readr::cols(.default=readr::col_character()), show_col_types=FALSE)
}
stopifnot(nrow(tables$S8A)==3L,nrow(tables$S8B)==5L,nrow(tables$S8C)==6L,
          all(tables$S8C$Met %in% c("Yes","No")))
# Read the validation object and verify S8C against the regenerated source.
validation_report <- readRDS("data/processed/cluster_validation.rds")
criteria_met <- sum(tables$S8C$Met == "Yes")
criteria_total <- nrow(tables$S8C)
criteria_order <- match(tables$S8C$Criterion, validation_report$validation_decision_table$criterion)
stopifnot(!anyNA(criteria_order), !anyDuplicated(criteria_order),
          criteria_met == validation_report$favourable_criteria_n,
          criteria_total == validation_report$total_criteria_n,
          all(tables$S8C$Met == ifelse(validation_report$validation_decision_table$favourable[criteria_order],"Yes","No")),
          isTRUE(all.equal(mclust::adjustedRandIndex(validation_report$primary_clusters,
            validation_report$primary_bootstrap_result$partition), 1)))
support_label <- tolower(validation_report$validation_support_level)
short_headers <- c("NFHS-6 indicator number"="ID", "Missing observations (n)"="Missing (n)", "High correlation flag"="Flagged")
names(tables$S6) <- ifelse(names(tables$S6) %in% names(short_headers), unname(short_headers[names(tables$S6)]), names(tables$S6))
# Display-only changes; source CSVs and analytical objects remain unchanged.
for (id in c("S2", "S3", "S5")) {
  x <- tables[[id]][["Higher value indicates"]]
  x[!is.na(x) & x == "Neutral"] <- "Context-dependent"
  tables[[id]][["Higher value indicates"]] <- x
}
names(tables$S5)[names(tables$S5) == "Complete State/UT observations"] <- "State/UT observations analysed (n)"
names(tables$S7A) <- c("Metric","PCA3 (primary)","PCA2")
tables$S7A$Metric <- sub("Calinski-Harabasz", "Calinski–Harabasz", tables$S7A$Metric, fixed=TRUE)
names(tables$S7B) <- c("State/UT","PCA3 profile","PCA2 matched profile")
titles <- setNames(meta$title,meta$table_id)
notes <- setNames(meta$footnote,meta$table_id)
titles <- c(titles,S6="Conceptual domains, epidemiological rationale and statistical assessment",S7A="Sensitivity to principal component retention: comparison of solutions",S7B="Geographical units changing cluster membership")
notes <- c(notes,S6="All 30 indicators demonstrated adequate variability and were retained. Missingness and correlation flags refer to pre-imputation assessment (absolute Pearson r ≥0.85). Domains and rationales were documented retrospectively. Indicator numbers and core definitions were checked against the NFHS-6 India fact sheets (IIPS, 2026).",S7A="Internal metrics were calculated within the respective PCA spaces. PCA2 labels were aligned to maximise agreement with the primary solution. This additional analysis was evaluated separately from the original validation framework.",S7B="Matched PCA2 labels do not represent independently characterised profiles.")
# Verify the PCA source object contains eigenvector coefficients.
pca_check <- readRDS("data/processed/dimension_reduction.rds")
stopifnot(isTRUE(all.equal(pca_check$loading_matrix, pca_check$pca_model$rotation)))
rm(pca_check)
titles[["S2"]] <- "Indicator loadings for the first three principal components"
titles <- c(titles,S8A="Bootstrap stability of the primary clusters",S8B="Agreement across algorithms and data representations",S8C="Validation decision framework")
notes <- c(notes,S8A="Based on 1000 bootstrap replicates. Dissolution and recovery counts are not complementary.",S8B="Reference: k-means with three principal components and three clusters. The additional two-PC sensitivity analysis is reported separately in Table S7.",S8C=sprintf("Thresholds evaluated using unrounded values. %d of %d criteria met: %s under the original validation framework.", criteria_met, criteria_total, support_label))
titles[["S3"]] <- "Standardised cluster centroids"
titles[["S4"]] <- "Internal validation of candidate k-means solutions"
notes[["S2"]] <- "PCA = principal component analysis. Loadings are eigenvector coefficients for the first three principal components. The dominant component has the largest absolute loading among these three components."
notes[["S4"]] <- "All solutions use the first three principal components. Lower composite rank scores indicate more favourable overall performance. The selected solution was k = 3."
notes[["S8A"]] <- "Based on 1000 bootstrap replicates. The bootstrap reference partition matched the saved primary solution after cluster-label alignment. Mean Jaccard categories: highly stable ≥0.85; stable 0.75 to <0.85; moderately stable 0.60 to <0.75; weak stability 0.50 to <0.60; unstable <0.50. Dissolution and recovery counts are those returned by fpc::clusterboot and are not complementary."
notes[["S8B"]] <- paste(notes[["S8B"]], "PAM = partitioning around medoids; PC = principal component; ARI = adjusted Rand index.")
notes[["S8C"]] <- paste(notes[["S8C"]], "ARI = adjusted Rand index. Thresholds are study-specific evaluation criteria, not universal standards.")
notes[["S3"]] <- paste(notes[["S3"]],"The overall mean is the unweighted mean across geographical units.")
notes[["S5"]] <- paste(notes[["S5"]],"These are descriptive effect sizes, not independent inferential measures. All 35 States/UTs were analysed after median imputation of two missing exclusive breastfeeding observations.")
legends <- c(S1A="Individual and cumulative proportions of variance explained by the principal components.",S1B="Observed and mean simulated eigenvalues. The first three observed eigenvalues exceeded their corresponding simulated means. The vertical dotted line marks the saved quantile-based recommendation of two components, not a quantile eigenvalue curve. Three components explained 61.2% of variance and were used for primary clustering.",S2="Standardised indicator profiles across the three health-transition clusters. Colours represent cluster-specific mean z-scores relative to the unweighted mean across 35 States/UTs. Red indicates above-average values and blue indicates below-average values, not favourable or adverse health status.",S3="Pearson correlation matrix of the 30 selected NFHS-6 indicators, calculated using pairwise complete observations before imputation. Red indicates positive correlations and blue indicates negative correlations.",S4="Average silhouette width, Calinski–Harabasz index and Dunn index for k-means solutions with two to six clusters based on three principal components. Each metric was independently z-score standardised across the five candidate solutions. Higher values indicate more favourable performance. The vertical dashed line identifies the selected three-cluster solution.",S5="Sensitivity of cluster membership to principal component retention. Flow widths count states and UTs. PCA2 labels were aligned with the primary solution. Twenty-nine of 35 units (82.9%) retained membership (ARI=0.547). Flows represent analytical classification differences, not temporal transitions.")
page_footer <- officer::block_list(officer::fpar(
  officer::ftext("Page ", officer::fp_text(font.family="Arial",font.size=9)),
  officer::run_word_field("PAGE"), fp_p=officer::fp_par(text.align="center")))
section <- officer::prop_section(footer_default=page_footer,page_size=officer::page_size(width=11.69,height=8.27,orient="landscape"),page_margins=officer::page_mar(top=.55,bottom=.55,left=.55,right=.55))
doc <- officer::body_set_default_section(officer::read_docx(),section)
add_heading <- function(doc, label) {
  officer::body_add_fpar(doc, officer::fpar(
    officer::ftext(label, officer::fp_text(font.family="Arial", font.size=13, bold=TRUE)),
    fp_p=officer::fp_par(padding.bottom=6, keep_with_next=TRUE)))
}
add_note <- function(doc, label) {
  officer::body_add_fpar(doc, officer::fpar(
    officer::ftext(label, officer::fp_text(font.family="Arial", font.size=9)),
    fp_p=officer::fp_par(padding.top=4)))
}
doc <- add_heading(doc,"Supplementary appendix")
doc <- officer::body_add_par(doc,"Mapping health transition in India: an ecological analysis of NFHS-6 state-level indicators",style="Normal")
for(id in names(tables)) {
 doc <- officer::body_add_break(doc)
 doc <- add_heading(doc,paste0("Supplementary Table ",id,". ",titles[[id]]))
 dat <- tables[[id]]
 ft <- make_publication_table(dat,id)
 if(id=="S6") ft <- flextable::width(ft,width=c(1.15,.55,1.85,.7,1.55,.55,.55,1.35,2.0))
 if(id=="S7A") ft <- flextable::width(ft,width=c(5,2,2))
 if(id=="S7B") ft <- flextable::width(ft,width=c(3,3,3))
 ft <- flextable::fit_to_width(ft,max_width=10.4)
 doc <- flextable::body_add_flextable(doc,ft,align="left")
 doc <- add_note(doc,paste("Note:",notes[[id]]))
}
for(id in names(figs)) {
 doc <- officer::body_add_break(doc)
 doc <- add_heading(doc,paste("Supplementary Figure",id))
 dim_img <- dim(png::readPNG(figs[[id]],native=TRUE))
 ratio <- dim_img[2]/dim_img[1]
 w <- min(10.3,if (id %in% c("S2","S3")) 5.9*ratio else 5.1*ratio)
 doc <- officer::body_add_fpar(doc, officer::fpar(officer::external_img(src=figs[[id]],width=w,height=w/ratio),fp_p=officer::fp_par(text.align="center")))
 doc <- add_note(doc,legends[[id]])
}
doc <- add_note(doc,"Abbreviations: ARI, adjusted Rand index; BMI, body mass index; NFHS-6, sixth National Family Health Survey; PAM, partitioning around medoids; PC, principal component; PCA, principal component analysis; UT, Union Territory.")
if(file.exists(out)) {
 backup <- sub("[.]docx$",paste0("_backup_",format(Sys.time(),"%Y%m%d_%H%M%S"),".docx"),out)
 stopifnot(file.copy(out,backup,overwrite=FALSE))
}
print(doc,target=out)
message("Created: ",out)
