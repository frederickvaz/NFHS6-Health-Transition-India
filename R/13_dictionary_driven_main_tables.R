# R/13_dictionary_driven_main_tables.R -----------------------------------
# Submission-ready main manuscript tables.
#
# Requires:
#   data/reference/indicator_dictionary_v2.csv
#   R/00_config.R
#   R/00_indicator_dictionary.R
#
# Produces:
#   outputs/manuscript/tables/
#     Table_1_PCA_summary_dictionary_v3.csv
#     Table_2_cluster_characteristics_dictionary_v3.csv
#     Manuscript_tables_dictionary_v3.docx

source(here::here("R", "00_config.R"))
source(here::here("R", "00_indicator_dictionary.R"))

required_packages <- c(
  "dplyr", "readr", "stringr", "tidyr",
  "officer", "flextable", "here"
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
output_dir <- here::here("outputs", "manuscript", "tables")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

first_existing_file <- function(paths, description) {
  available <- paths[file.exists(paths)]

  if (length(available) == 0L) {
    stop(
      "Could not find ", description, ". Checked:\n",
      paste(paths, collapse = "\n"),
      call. = FALSE
    )
  }

  available[1]
}

# -----------------------------------------------------------------------
# Build a robust alias table for indicator-name replacement
# -----------------------------------------------------------------------

normalise_label_key <- function(x) {
  x |>
    as.character() |>
    stringr::str_to_lower() |>
    stringr::str_replace_all("[^a-z0-9]+", " ") |>
    stringr::str_squish()
}

alias_table <- indicator_dictionary |>
  dplyr::transmute(
    variable_name,
    publication_label,
    alias_variable = variable_name |>
      stringr::str_remove("_[0-9]+$") |>
      stringr::str_replace_all("_", " "),
    alias_publication = publication_label,
    alias_figure = figure_label
  ) |>
  tidyr::pivot_longer(
    cols = dplyr::starts_with("alias_"),
    names_to = "alias_source",
    values_to = "alias"
  ) |>
  dplyr::mutate(alias_key = normalise_label_key(alias)) |>
  dplyr::select(alias_key, publication_label, variable_name)

pca_alias_path <- file.path(source_dir, "pca_loadings_all.csv")

if (file.exists(pca_alias_path)) {
  pca_alias <- readr::read_csv(
    pca_alias_path,
    show_col_types = FALSE
  )

  if (all(c("variable", "indicator_label") %in% names(pca_alias))) {
    pca_alias <- pca_alias |>
      dplyr::distinct(variable, indicator_label) |>
      dplyr::left_join(
        indicator_dictionary |>
          dplyr::select(
            variable_name,
            publication_label
          ),
        by = c("variable" = "variable_name")
      ) |>
      dplyr::filter(!is.na(publication_label)) |>
      dplyr::transmute(
        alias_key = normalise_label_key(indicator_label),
        publication_label,
        variable_name = variable
      )

    alias_table <- dplyr::bind_rows(
      alias_table,
      pca_alias
    )
  }
}

alias_table <- alias_table |>
  dplyr::filter(
    !is.na(alias_key),
    alias_key != "",
    !is.na(publication_label),
    publication_label != ""
  ) |>
  dplyr::distinct(alias_key, .keep_all = TRUE)

standardize_indicator_list <- function(text_vector) {
  vapply(
    text_vector,
    FUN.VALUE = character(1),
    FUN = function(text_value) {
      if (is.na(text_value) || stringr::str_squish(text_value) == "") {
        return("")
      }

      parts <- stringr::str_split(
        text_value,
        pattern = "\\s*;\\s*"
      )[[1]]

      converted <- vapply(
        parts,
        FUN.VALUE = character(1),
        FUN = function(part) {
          z_suffix <- stringr::str_extract(
            part,
            "\\s*\\(\\s*z\\s*=\\s*[-+]?[0-9.]+\\s*\\)\\s*$"
          )

          raw_label <- if (is.na(z_suffix)) {
            stringr::str_squish(part)
          } else {
            stringr::str_squish(
              stringr::str_remove(
                part,
                "\\s*\\(\\s*z\\s*=\\s*[-+]?[0-9.]+\\s*\\)\\s*$"
              )
            )
          }

          matched_label <- alias_table$publication_label[
            match(
              normalise_label_key(raw_label),
              alias_table$alias_key
            )
          ]

          if (is.na(matched_label)) {
            matched_label <- raw_label
          }

          if (is.na(z_suffix)) {
            matched_label
          } else {
            paste0(
              matched_label,
              " ",
              stringr::str_replace_all(z_suffix, "\\s+", "")
            )
          }
        }
      )

      paste(converted, collapse = "; ")
    }
  )
}

# -----------------------------------------------------------------------
# Table 1: PCA summary
# -----------------------------------------------------------------------

eigenvalues <- readr::read_csv(
  first_existing_file(
    c(
      file.path(source_dir, "pca_eigenvalues_variance.csv"),
      file.path(source_dir, "pca_variance_explained.csv")
    ),
    "PCA eigenvalue table"
  ),
  show_col_types = FALSE
)

loadings <- readr::read_csv(
  first_existing_file(
    c(
      file.path(source_dir, "pca_loadings_all.csv"),
      file.path(source_dir, "pca_top_loadings.csv")
    ),
    "PCA loading table"
  ),
  show_col_types = FALSE
)

pc_column <- intersect(c("component", "PC", "pc"), names(loadings))[1]
variable_column <- intersect(
  c("variable", "variable_name", "indicator", "Indicator"),
  names(loadings)
)[1]
loading_column <- intersect(c("loading", "Loading"), names(loadings))[1]

if (any(is.na(c(pc_column, variable_column, loading_column)))) {
  stop(
    "Could not identify component, indicator, or loading columns in the PCA loading table.",
    call. = FALSE
  )
}

top_loadings <- loadings |>
  dplyr::filter(.data[[pc_column]] %in% c("PC1", "PC2", "PC3")) |>
  dplyr::mutate(
    Indicator = dictionary_label(
      .data[[variable_column]],
      label_type = "publication"
    ),
    Loading = as.numeric(.data[[loading_column]])
  ) |>
  dplyr::group_by(.data[[pc_column]]) |>
  dplyr::summarise(
    `Dominant positive loadings` = {
      idx <- which(Loading > 0)
      if (length(idx) == 0L) {
        ""
      } else {
        selected <- idx[
          order(abs(Loading[idx]), decreasing = TRUE)
        ][seq_len(min(4L, length(idx)))]
        paste(Indicator[selected], collapse = "; ")
      }
    },
    `Dominant negative loadings` = {
      idx <- which(Loading < 0)
      if (length(idx) == 0L) {
        ""
      } else {
        selected <- idx[
          order(abs(Loading[idx]), decreasing = TRUE)
        ][seq_len(min(4L, length(idx)))]
        paste(Indicator[selected], collapse = "; ")
      }
    },
    .groups = "drop"
  )

eigen_pc_column <- intersect(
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
  eigen_pc_column,
  variance_column,
  cumulative_column
)))) {
  stop(
    "Could not identify PCA variance columns.",
    call. = FALSE
  )
}

pc_interpretation <- c(
  PC1 = "Nutrition and epidemiological transition",
  PC2 = "Behavioural risk profile",
  PC3 = "Health-service utilization and social development"
)

table_1 <- eigenvalues |>
  dplyr::filter(
    .data[[eigen_pc_column]] %in% c("PC1", "PC2", "PC3")
  ) |>
  dplyr::transmute(
    `Principal component` = .data[[eigen_pc_column]],
    `Variance explained (%)` = round(
      as.numeric(.data[[variance_column]]),
      1
    ),
    `Cumulative variance (%)` = round(
      as.numeric(.data[[cumulative_column]]),
      1
    )
  ) |>
  dplyr::left_join(
    top_loadings,
    by = stats::setNames(
      pc_column,
      "Principal component"
    )
  ) |>
  dplyr::mutate(
    Interpretation = unname(
      pc_interpretation[`Principal component`]
    )
  )

readr::write_csv(
  table_1,
  file.path(
    output_dir,
    "Table_1_PCA_summary_dictionary_v3.csv"
  )
)

# -----------------------------------------------------------------------
# Table 2: Cluster characteristics
# -----------------------------------------------------------------------

cluster_summary <- readr::read_csv(
  first_existing_file(
    c(
      file.path(source_dir, "cluster_interpretation_summary.csv"),
      file.path(source_dir, "manuscript_cluster_profile_table.csv")
    ),
    "cluster interpretation summary"
  ),
  show_col_types = FALSE
)

required_cluster_columns <- c(
  "cluster",
  "n_states_uts",
  "strongest_above_mean",
  "strongest_below_mean"
)

missing_cluster_columns <- setdiff(
  required_cluster_columns,
  names(cluster_summary)
)

if (length(missing_cluster_columns) > 0L) {
  stop(
    "Cluster summary is missing columns: ",
    paste(missing_cluster_columns, collapse = ", "),
    call. = FALSE
  )
}

representative_states <- c(
  "1" = "Arunachal Pradesh; Mizoram; Nagaland; Sikkim",
  "2" = "Bihar; Jharkhand; Madhya Pradesh; Odisha; Uttar Pradesh",
  "3" = "Goa; Kerala; Maharashtra; Tamil Nadu; Telangana"
)

table_2 <- cluster_summary |>
  dplyr::transmute(
    Cluster = as.character(cluster),
    `Cluster name` = unname(
      cluster_name_map[as.character(cluster)]
    ),
    `Number of States/UTs` = as.integer(n_states_uts),
    `Characteristic indicators above the national mean` =
      standardize_indicator_list(strongest_above_mean),
    `Characteristic indicators below the national mean` =
      standardize_indicator_list(strongest_below_mean),
    `Representative States/UTs` =
      unname(
        representative_states[as.character(cluster)]
      )
  )

readr::write_csv(
  table_2,
  file.path(
    output_dir,
    "Table_2_cluster_characteristics_dictionary_v3.csv"
  )
)

# -----------------------------------------------------------------------
# Word export
# -----------------------------------------------------------------------

format_table <- function(data, widths) {
  flextable::flextable(data) |>
    flextable::theme_booktabs() |>
    flextable::bold(part = "header") |>
    flextable::fontsize(size = 8.0, part = "all") |>
    flextable::valign(
      valign = "top",
      part = "all"
    ) |>
    flextable::align(
      align = "center",
      j = intersect(
        c(
          "Principal component",
          "Variance explained (%)",
          "Cumulative variance (%)",
          "Cluster",
          "Number of States/UTs"
        ),
        names(data)
      ),
      part = "all"
    ) |>
    flextable::set_table_properties(
      layout = "fixed",
      width = 1
    ) |>
    flextable::width(
      j = seq_along(widths),
      width = widths
    ) |>
    flextable::paginate(
      init = TRUE,
      hdr_ftr = TRUE
    )
}

landscape_section <- officer::prop_section(
  page_size = officer::page_size(
    orient = "landscape"
  ),
  page_margins = officer::page_mar(
    top = 0.42,
    bottom = 0.42,
    left = 0.42,
    right = 0.42,
    header = 0.2,
    footer = 0.2
  ),
  type = "continuous"
)

doc <- officer::read_docx() |>
  officer::body_set_default_section(
    landscape_section
  )

doc <- doc |>
  officer::body_add_par(
    "Table 1. Principal component analysis summary",
    style = "heading 1"
  ) |>
  flextable::body_add_flextable(
    format_table(
      table_1,
      widths = c(
        0.75, 0.85, 0.90, 2.80, 2.80, 2.10
      )
    )
  ) |>
  officer::body_add_break() |>
  officer::body_add_par(
    "Table 2. Characteristics of identified health-transition clusters",
    style = "heading 1"
  ) |>
  flextable::body_add_flextable(
    format_table(
      table_2,
      widths = c(
        0.45, 1.10, 0.70, 3.20, 3.20, 1.80
      )
    )
  )

output_path <- file.path(
  output_dir,
  "Manuscript_tables_dictionary_v3.docx"
)

print(doc, target = output_path)

message(
  "\nScript 13 completed.\nCreated:\n",
  output_path
)
