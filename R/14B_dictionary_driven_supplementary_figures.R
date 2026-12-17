# R/14B_dictionary_driven_supplementary_figures.R ------------------------
# Submission-ready supplementary figures.
#
# Requires:
#   data/reference/indicator_dictionary_v2.csv
#   R/00_config.R
#   R/00_indicator_dictionary.R
#
# Produces:
#   Supplementary Figures S1-S4 as PNG, TIFF, and PDF.

source(here::here("R", "00_config.R"))
source(here::here("R", "00_indicator_dictionary.R"))

required_packages <- c(
  "dplyr", "ggplot2", "readr", "tidyr",
  "stringr", "here", "scales"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0L) {
  stop(
    "Install these packages first: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

source_dir <- here::here("outputs", "tables")
output_dir <- here::here(
  "outputs", "manuscript", "supplementary", "figures"
)

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

read_required_csv <- function(filename) {
  path <- file.path(source_dir, filename)

  if (!file.exists(path)) {
    stop(
      "Missing source file: ",
      path,
      call. = FALSE
    )
  }

  readr::read_csv(
    path,
    show_col_types = FALSE
  )
}

save_publication_figure <- function(
    plot_object,
    filename_stem,
    width,
    height
) {
  ggplot2::ggsave(
    filename = file.path(
      output_dir,
      paste0(filename_stem, ".png")
    ),
    plot = plot_object,
    width = width,
    height = height,
    units = "in",
    dpi = 600,
    bg = "white"
  )

  ggplot2::ggsave(
    filename = file.path(
      output_dir,
      paste0(filename_stem, ".tiff")
    ),
    plot = plot_object,
    width = width,
    height = height,
    units = "in",
    dpi = 600,
    compression = "lzw",
    bg = "white"
  )

  ggplot2::ggsave(
    filename = file.path(
      output_dir,
      paste0(filename_stem, ".pdf")
    ),
    plot = plot_object,
    width = width,
    height = height,
    units = "in",
    device = grDevices::cairo_pdf,
    bg = "white"
  )
}

# -----------------------------------------------------------------------
# Figure S1: Scree plot
# -----------------------------------------------------------------------

eigenvalues <- read_required_csv(
  "pca_eigenvalues_variance.csv"
)

pc_column <- intersect(
  c("component", "PC", "pc"),
  names(eigenvalues)
)[1]

variance_column <- intersect(
  c(
    "variance_percent",
    "variance_explained_percent",
    "percent_variance"
  ),
  names(eigenvalues)
)[1]

cumulative_column <- intersect(
  c(
    "cumulative_percent",
    "cumulative_variance_percent",
    "cumulative_variance"
  ),
  names(eigenvalues)
)[1]

if (any(is.na(c(
  pc_column,
  variance_column,
  cumulative_column
)))) {
  stop(
    "Could not identify the required scree-plot columns.",
    call. = FALSE
  )
}

scree_data <- eigenvalues |>
  dplyr::transmute(
    Component = as.character(
      .data[[pc_column]]
    ),
    Component_number = readr::parse_number(
      as.character(.data[[pc_column]])
    ),
    Variance = as.numeric(
      .data[[variance_column]]
    ),
    Cumulative = as.numeric(
      .data[[cumulative_column]]
    )
  ) |>
  dplyr::arrange(Component_number)

x_breaks <- scree_data$Component_number[
  scree_data$Component_number == 1 |
    scree_data$Component_number %% 2 == 0
]

figure_s1 <- ggplot2::ggplot(
  scree_data,
  ggplot2::aes(
    x = Component_number,
    y = Variance
  )
) +
  ggplot2::geom_col(
    ggplot2::aes(fill = "Variance explained"),
    width = 0.72,
    colour = "grey30",
    linewidth = 0.30
  ) +
  ggplot2::geom_line(
    ggplot2::aes(
      y = Cumulative,
      linetype = "Cumulative variance",
      group = 1
    ),
    linewidth = 0.70,
    colour = "black"
  ) +
  ggplot2::geom_point(
    ggplot2::aes(
      y = Cumulative,
      shape = "Cumulative variance"
    ),
    size = 1.8,
    colour = "black"
  ) +
  ggplot2::scale_fill_manual(
    values = c("Variance explained" = "grey72"),
    name = NULL
  ) +
  ggplot2::scale_linetype_manual(
    values = c("Cumulative variance" = "solid"),
    name = NULL
  ) +
  ggplot2::scale_shape_manual(
    values = c("Cumulative variance" = 16),
    name = NULL
  ) +
  ggplot2::scale_x_continuous(
    breaks = x_breaks,
    labels = paste0("PC", x_breaks),
    expand = ggplot2::expansion(
      mult = c(0.01, 0.02)
    )
  ) +
  ggplot2::scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 20),
    expand = ggplot2::expansion(
      mult = c(0, 0.02)
    )
  ) +
  ggplot2::labs(
    title = "Scree plot showing variance explained by principal components",
    x = "Principal component",
    y = "Variance (%)"
  ) +
  ggplot2::theme_classic(
    base_size = 11
  ) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(
      face = "bold",
      hjust = 0.5,
      size = 13
    ),
    axis.text.x = ggplot2::element_text(
      angle = 45,
      hjust = 1,
      vjust = 1,
      size = 8.5
    ),
    axis.title = ggplot2::element_text(
      face = "plain"
    ),
    legend.position = "bottom",
    legend.box = "horizontal",
    legend.text = ggplot2::element_text(size = 9),
    plot.margin = ggplot2::margin(
      10, 12, 10, 10
    )
  )

save_publication_figure(
  plot_object = figure_s1,
  filename_stem =
    "Supplementary_Figure_S1_scree_plot",
  width = 8.2,
  height = 6.1
)

# -----------------------------------------------------------------------
# Figure S2: Standardized cluster-profile heatmap
# -----------------------------------------------------------------------

profile_data <- read_required_csv(
  "cluster_standardized_profiles.csv"
) |>
  tidyr::pivot_longer(
    cols = -dplyr::any_of(
      c("cluster", "n_states_uts")
    ),
    names_to = "variable_name",
    values_to = "z"
  ) |>
  dplyr::mutate(
    Cluster = factor(
      unname(
        cluster_name_map[
          as.character(cluster)
        ]
      ),
      levels = unname(cluster_name_map)
    ),
    Indicator = dictionary_label(
      variable_name,
      label_type = "figure"
    )
  ) |>
  dplyr::left_join(
    indicator_dictionary |>
      dplyr::select(
        variable_name,
        domain_order,
        direction_order,
        factsheet_number
      ),
    by = "variable_name"
  ) |>
  dplyr::arrange(
    domain_order,
    direction_order,
    factsheet_number
  )

profile_data$Indicator <- factor(
  profile_data$Indicator,
  levels = rev(
    unique(profile_data$Indicator)
  )
)

figure_s2 <- ggplot2::ggplot(
  profile_data,
  ggplot2::aes(
    x = Cluster,
    y = Indicator,
    fill = z
  )
) +
  ggplot2::geom_tile(
    colour = "white",
    linewidth = 0.30
  ) +
  ggplot2::scale_fill_gradient2(
    low = "#2166AC",
    mid = "white",
    high = "#B2182B",
    midpoint = 0,
    name = "Standardized cluster centroid (z-score)"
  ) +
  ggplot2::guides(
    fill = ggplot2::guide_colourbar(
      title.position = "top",
      title.hjust = 0.5,
      barheight = grid::unit(
        2.5,
        "cm"
      ),
      barwidth = grid::unit(
        0.45,
        "cm"
      )
    )
  ) +
  ggplot2::labs(
    title =
      "Standardized profiles of health-transition clusters",
    x = NULL,
    y = NULL
  ) +
  ggplot2::theme_minimal(
    base_size = 10
  ) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(
      face = "bold",
      hjust = 0.5,
      size = 12.5
    ),
    panel.grid = ggplot2::element_blank(),
    axis.text.x = ggplot2::element_text(
      angle = 20,
      hjust = 1,
      size = 9.0
    ),
    axis.text.y = ggplot2::element_text(
      size = 8.6
    ),
    legend.title = ggplot2::element_text(
      size = 9,
      face = "plain"
    ),
    legend.text = ggplot2::element_text(
      size = 8
    ),
    plot.margin = ggplot2::margin(
      8, 12, 8, 8
    )
  )

save_publication_figure(
  plot_object = figure_s2,
  filename_stem =
    "Supplementary_Figure_S2_cluster_profile_heatmap",
  width = 8.8,
  height = 10.4
)

# -----------------------------------------------------------------------
# Figure S3: Correlation matrix
# -----------------------------------------------------------------------

correlation_matrix_path <- here::here(
  "outputs",
  "supplementary",
  "correlation_matrix.csv"
)

if (!file.exists(correlation_matrix_path)) {
  stop(
    "Correlation matrix file not found:\n",
    correlation_matrix_path,
    call. = FALSE
  )
}

message(
  "Using correlation matrix for Figure S3: ",
  correlation_matrix_path
)

correlation_source <- readr::read_csv(
  correlation_matrix_path,
  show_col_types = FALSE,
  name_repair = "minimal"
)

# First unnamed column contains row-variable names
row_variables <- as.character(
  correlation_source[[1]]
)

correlation_values <- correlation_source[
  ,
  -1,
  drop = FALSE
]

# Validate matrix dimensions
if (nrow(correlation_values) != ncol(correlation_values)) {
  stop(
    paste0(
      "Correlation matrix is not square: ",
      nrow(correlation_values),
      " rows and ",
      ncol(correlation_values),
      " columns."
    ),
    call. = FALSE
  )
}

if (length(row_variables) != nrow(correlation_values)) {
  stop(
    "Number of row labels does not match the number of matrix rows.",
    call. = FALSE
  )
}

# Convert matrix entries to numeric
correlation_matrix <- correlation_values |>
  dplyr::mutate(
    dplyr::across(
      dplyr::everything(),
      as.numeric
    )
  ) |>
  as.matrix()

rownames(correlation_matrix) <- row_variables
colnames(correlation_matrix) <- names(
  correlation_values
)

# Confirm row and column variables match
if (!setequal(
  rownames(correlation_matrix),
  colnames(correlation_matrix)
)) {
  stop(
    "Row and column variable names in the correlation matrix do not match.",
    call. = FALSE
  )
}

# Dictionary order and figure labels
label_lookup <- indicator_dictionary |>
  dplyr::filter(
    variable_name %in% rownames(correlation_matrix)
  ) |>
  dplyr::select(
    variable_name,
    figure_label,
    domain_order,
    direction_order,
    factsheet_number
  ) |>
  dplyr::arrange(
    domain_order,
    direction_order,
    factsheet_number
  )

unmatched_variables <- setdiff(
  rownames(correlation_matrix),
  label_lookup$variable_name
)

if (length(unmatched_variables) > 0L) {
  stop(
    paste0(
      "These correlation-matrix variables were not found in ",
      "indicator_dictionary_v2.csv:\n",
      paste(
        unmatched_variables,
        collapse = ", "
      )
    ),
    call. = FALSE
  )
}

if (anyDuplicated(label_lookup$figure_label)) {
  stop(
    "Duplicate figure labels were found in the indicator dictionary.",
    call. = FALSE
  )
}

ordered_variables <- label_lookup$variable_name
ordered_labels <- label_lookup$figure_label

# Reorder both dimensions identically
correlation_matrix <- correlation_matrix[
  ordered_variables,
  ordered_variables,
  drop = FALSE
]

correlation_data <- as.data.frame(
  as.table(correlation_matrix),
  stringsAsFactors = FALSE
) |>
  dplyr::transmute(
    x_variable = as.character(Var1),
    y_variable = as.character(Var2),
    Correlation = as.numeric(Freq)
  ) |>
  dplyr::left_join(
    label_lookup |>
      dplyr::transmute(
        x_variable = variable_name,
        x_label = figure_label
      ),
    by = "x_variable"
  ) |>
  dplyr::left_join(
    label_lookup |>
      dplyr::transmute(
        y_variable = variable_name,
        y_label = figure_label
      ),
    by = "y_variable"
  ) |>
  dplyr::mutate(
    x_label = factor(
      x_label,
      levels = ordered_labels
    ),
    y_label = factor(
      y_label,
      levels = rev(ordered_labels)
    )
  )

figure_s3 <- ggplot2::ggplot(
  correlation_data,
  ggplot2::aes(
    x = x_label,
    y = y_label,
    fill = Correlation
  )
) +
  ggplot2::geom_tile() +
  ggplot2::scale_fill_gradient2(
    low = "#2166AC",
    mid = "white",
    high = "#B2182B",
    midpoint = 0,
    limits = c(-1, 1),
    breaks = c(-1, -0.5, 0, 0.5, 1),
    name = "Pearson\ncorrelation"
  ) +
  ggplot2::coord_fixed() +
  ggplot2::labs(
    title =
      "Correlation matrix of NFHS-6 health indicators",
    x = NULL,
    y = NULL
  ) +
  ggplot2::theme_minimal(
    base_size = 8.5
  ) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(
      face = "bold",
      hjust = 0.5,
      size = 12.5
    ),
    panel.grid = ggplot2::element_blank(),
    axis.text.x = ggplot2::element_text(
      angle = 75,
      hjust = 1,
      vjust = 1,
      size = 7.8
    ),
    axis.text.y = ggplot2::element_text(
      size = 7.8
    ),
    legend.title = ggplot2::element_text(
      size = 8.5
    ),
    legend.text = ggplot2::element_text(
      size = 8
    ),
    plot.margin = ggplot2::margin(
      8,
      12,
      14,
      8
    )
  )

save_publication_figure(
  plot_object = figure_s3,
  filename_stem =
    "Supplementary_Figure_S3_indicator_correlation_matrix",
  width = 11.4,
  height = 10.8
)

message(
  "Figure S3 created successfully using ",
  length(ordered_variables),
  " indicators."
)

# -----------------------------------------------------------------------
# Figure S4: Cluster validation
# -----------------------------------------------------------------------

validation_data <- read_required_csv(
  "cluster_primary_method_metrics.csv"
) |>
  dplyr::filter(
    representation == "PCA_3PC",
    method == "kmeans"
  ) |>
  dplyr::select(
    k,
    average_silhouette,
    calinski_harabasz,
    dunn_index
  ) |>
  tidyr::pivot_longer(
    cols = -k,
    names_to = "Metric",
    values_to = "Value"
  ) |>
  dplyr::group_by(Metric) |>
  dplyr::mutate(
    Standardized = as.numeric(
      scale(Value)
    )
  ) |>
  dplyr::ungroup() |>
  dplyr::mutate(
    Metric = dplyr::recode(
      Metric,
      average_silhouette =
        "Average silhouette",
      calinski_harabasz =
        "Calinski–Harabasz index",
      dunn_index =
        "Dunn index"
    )
  )

stopifnot(
  nrow(validation_data) == 15L,
  dplyr::n_distinct(validation_data$k) == 5L,
  dplyr::n_distinct(validation_data$Metric) == 3L,
  setequal(validation_data$k, 2:6),
  all(table(validation_data$Metric) == 5L),
  all(table(validation_data$k) == 3L),
  all(is.finite(validation_data$Standardized))
)

figure_s4 <- ggplot2::ggplot(
  validation_data,
  ggplot2::aes(
    x = k,
    y = Standardized,
    linetype = Metric,
    shape = Metric
  )
) +
  ggplot2::geom_line(
    linewidth = 0.75
  ) +
  ggplot2::geom_point(
    size = 2.4
  ) +
  ggplot2::geom_vline(
    xintercept = 3,
    linetype = "dashed",
    linewidth = 0.50
  ) +
  ggplot2::annotate(
    geom = "text",
    x = 3.06,
    y = max(validation_data$Standardized, na.rm = TRUE) + 0.05,
    label = "Selected solution (k = 3)",
    hjust = 0,
    vjust = 0,
    size = 3.3
  ) +
  ggplot2::scale_x_continuous(
    breaks = sort(
      unique(validation_data$k)
    )
  ) +
  ggplot2::labs(
    title =
      "Internal validation metrics for candidate k-means cluster solutions",
    x = "Number of clusters (k)",
    y = "Standardized validation statistic",
    linetype = NULL,
    shape = NULL
  ) +
  ggplot2::theme_classic(
    base_size = 11
  ) +
  ggplot2::theme(
    plot.title = ggplot2::element_text(
      face = "bold",
      hjust = 0.5
    ),
    legend.position = "bottom"
  )

save_publication_figure(
  plot_object = figure_s4,
  filename_stem =
    "Supplementary_Figure_S4_cluster_validation",
  width = 8,
  height = 5.8
)

message(
  "\nScript 14B completed.\nFigures written to:\n",
  output_dir
)
