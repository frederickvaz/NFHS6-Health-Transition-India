# R/12_mapping.R ----------------------------------------------------------
# Optional spatial visualization of the final NFHS-6 health-transition clusters
# using a user-supplied India State/UT boundary file.
#
# Expected boundary file:
#   data/spatial/India_State_Boundary.shp
#
# Required analysis object:
#   data/processed/cluster_characterization.rds
#
# Outputs:
#   outputs/maps/india_health_transition_clusters.png
#   outputs/maps/india_health_transition_clusters.pdf
#   outputs/maps/india_health_transition_clusters.tiff
#   outputs/supplementary/map_join_audit.csv
#   outputs/supplementary/unmatched_map_names.csv
#   data/processed/cluster_map_data.rds

# -------------------------------------------------------------------------
# 1. Setup
# -------------------------------------------------------------------------

source(here::here("R", "00_config.R"))

required_packages <- c(
  "dplyr",
  "ggplot2",
  "here",
  "readr",
  "sf",
  "stringr",
  "tibble"
)

missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing_packages) > 0L) {
  stop(
    "Install the following packages before running Script 12: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

spatial_dir <- here::here("data", "spatial")
processed_dir <- here::here("data", "processed")
map_dir <- here::here("outputs", "maps")
supplementary_dir <- here::here("outputs", "supplementary")

dir.create(spatial_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(processed_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(map_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(supplementary_dir, recursive = TRUE, showWarnings = FALSE)

# -------------------------------------------------------------------------
# 2. Load cluster membership
# -------------------------------------------------------------------------

characterization_path <- file.path(
  processed_dir,
  "cluster_characterization.rds"
)

if (!file.exists(characterization_path)) {
  stop(
    "Required file not found:\n",
    characterization_path,
    "\nRun Script 10 before Script 12.",
    call. = FALSE
  )
}

cluster_characterization <- readRDS(characterization_path)

membership_candidates <- c(
  "membership",
  "cluster_membership",
  "assignments",
  "cluster_assignments"
)

membership_name <- membership_candidates[
  membership_candidates %in% names(cluster_characterization)
][1]

if (length(membership_name) == 0L || is.na(membership_name)) {
  stop(
    "No cluster membership table was found in cluster_characterization.rds.",
    call. = FALSE
  )
}

cluster_membership_raw <- cluster_characterization[[membership_name]]

if (!is.data.frame(cluster_membership_raw)) {
  stop(
    "The cluster membership object is not a data frame.",
    call. = FALSE
  )
}

state_candidates <- c(
  "State",
  "state",
  "STATE",
  "State_UT",
  "state_ut"
)

cluster_candidates <- c(
  "cluster",
  "Cluster",
  "CLUSTER"
)

state_field <- state_candidates[
  state_candidates %in% names(cluster_membership_raw)
][1]

cluster_field <- cluster_candidates[
  cluster_candidates %in% names(cluster_membership_raw)
][1]

if (is.na(state_field) || is.na(cluster_field)) {
  stop(
    "Could not identify the State and cluster columns in the membership table.\n",
    "Available columns: ",
    paste(names(cluster_membership_raw), collapse = ", "),
    call. = FALSE
  )
}

cluster_membership <- cluster_membership_raw |>
  dplyr::transmute(
    membership_state = stringr::str_squish(
      as.character(.data[[state_field]])
    ),
    cluster = as.character(.data[[cluster_field]])
  ) |>
  dplyr::distinct()

if (anyDuplicated(cluster_membership$membership_state) > 0L) {
  duplicate_states <- cluster_membership |>
    dplyr::count(membership_state) |>
    dplyr::filter(n > 1L) |>
    dplyr::pull(membership_state)

  stop(
    "Duplicate State/UT records found in cluster membership: ",
    paste(duplicate_states, collapse = ", "),
    call. = FALSE
  )
}

cluster_labels <- c(
  "1" = "Behavioural Risk Transition",
  "2" = "Undernutrition Transition",
  "3" = "Advanced Health Transition"
)

cluster_membership <- cluster_membership |>
  dplyr::mutate(
    cluster_label = unname(cluster_labels[cluster]),
    cluster_label = factor(
      cluster_label,
      levels = unname(cluster_labels)
    )
  )

if (any(is.na(cluster_membership$cluster_label))) {
  unknown_clusters <- unique(
    cluster_membership$cluster[
      is.na(cluster_membership$cluster_label)
    ]
  )

  stop(
    "Unrecognised cluster code(s): ",
    paste(unknown_clusters, collapse = ", "),
    call. = FALSE
  )
}

# -------------------------------------------------------------------------
# 3. Locate and read spatial boundary file
# -------------------------------------------------------------------------

preferred_boundary <- file.path(
  spatial_dir,
  "India_State_Boundary.shp"
)

if (file.exists(preferred_boundary)) {
  boundary_path <- preferred_boundary
} else {
  spatial_files <- list.files(
    spatial_dir,
    pattern = "\\.(shp|gpkg|geojson)$",
    full.names = TRUE,
    ignore.case = TRUE
  )

  if (length(spatial_files) == 0L) {
    stop(
      "No India State/UT boundary file found in:\n",
      spatial_dir,
      "\nPlace India_State_Boundary.shp and its companion files there.",
      call. = FALSE
    )
  }

  boundary_path <- spatial_files[1]

  if (length(spatial_files) > 1L) {
    warning(
      "Multiple spatial files found. Using:\n",
      boundary_path,
      call. = FALSE
    )
  }
}

message("Reading spatial boundary file: ", basename(boundary_path))

boundary <- sf::st_read(
  boundary_path,
  quiet = TRUE
)

if (!inherits(boundary, "sf") || nrow(boundary) == 0L) {
  stop(
    "The selected boundary file could not be read as a non-empty sf object.",
    call. = FALSE
  )
}

boundary_state_candidates <- c(
  "STATE",
  "State",
  "state",
  "STATE_NAME",
  "State_Name",
  "ST_NM",
  "st_nm",
  "NAME_1",
  "NAME",
  "name"
)

boundary_state_field <- boundary_state_candidates[
  boundary_state_candidates %in% names(boundary)
][1]

if (is.na(boundary_state_field)) {
  stop(
    "Could not identify the State/UT name field in the boundary file.\n",
    "Available columns: ",
    paste(names(boundary), collapse = ", "),
    call. = FALSE
  )
}

boundary <- boundary |>
  dplyr::mutate(
    boundary_state_original = as.character(
      .data[[boundary_state_field]]
    )
  )

# -------------------------------------------------------------------------
# 4. Harmonise names
# -------------------------------------------------------------------------

normalize_state_name <- function(x) {
  x |>
    as.character() |>
    stringr::str_squish() |>
    stringr::str_to_lower() |>
    stringr::str_replace_all("&", " and ") |>
    stringr::str_replace_all("[[:punct:]]", " ") |>
    stringr::str_squish()
}

state_crosswalk <- tibble::tribble(
  ~boundary_normalized, ~membership_normalized,
  "andaman and nicobar", "andaman and nicobar islands",
  "andaman nicobar", "andaman and nicobar islands",
  "andaman and nicobar islands", "andaman and nicobar islands",
  "dadra and nagar haveli and daman and diu",
  "dadra and nagar haveli and daman and diu",
  "dadra nagar haveli and daman diu",
  "dadra and nagar haveli and daman and diu",
  "jammu kashmir", "jammu and kashmir",
  "jammu and kashmir", "jammu and kashmir",
  "nct of delhi", "delhi",
  "national capital territory of delhi", "delhi",
  "orissa", "odisha",
  "pondicherry", "puducherry",
  "uttaranchal", "uttarakhand"
)

membership_lookup <- cluster_membership |>
  dplyr::mutate(
    membership_normalized = normalize_state_name(
      membership_state
    )
  )

boundary_prepared <- boundary |>
  dplyr::mutate(
    boundary_normalized = normalize_state_name(
      boundary_state_original
    ),
    is_interstate_disputed_area = stringr::str_detect(
      boundary_normalized,
      "^disputed\\b"
    )
  ) |>
  dplyr::left_join(
    state_crosswalk,
    by = "boundary_normalized"
  ) |>
  dplyr::mutate(
    join_name = dplyr::coalesce(
      membership_normalized,
      boundary_normalized
    )
  )

# IMPORTANT:
# The State column from cluster membership is renamed to membership_state
# before the join, preventing State.x / State.y collisions.
mapped <- boundary_prepared |>
  dplyr::left_join(
    membership_lookup |>
      dplyr::select(
        membership_state,
        membership_normalized,
        cluster,
        cluster_label
      ),
    by = c(
      "join_name" = "membership_normalized"
    )
  ) |>
  dplyr::mutate(
    map_status = dplyr::case_when(
      is_interstate_disputed_area ~ "Inter-state disputed polygon",
      !is.na(cluster) ~ "Matched",
      boundary_normalized == "manipur" ~ "Excluded from analysis",
      TRUE ~ "Unmatched"
    )
  )

if (any(!sf::st_is_valid(mapped), na.rm = TRUE)) {
  message("Repairing invalid spatial geometries.")
  mapped <- sf::st_make_valid(mapped)
}

# -------------------------------------------------------------------------
# 5. Audit joins
# -------------------------------------------------------------------------

map_join_audit <- mapped |>
  sf::st_drop_geometry() |>
  dplyr::transmute(
    boundary_state = boundary_state_original,
    normalized_boundary_name = boundary_normalized,
    matched_membership_state = membership_state,
    cluster,
    cluster_label = as.character(cluster_label),
    map_status
  ) |>
  dplyr::arrange(
    map_status,
    boundary_state
  )

readr::write_csv(
  map_join_audit,
  file.path(
    supplementary_dir,
    "map_join_audit.csv"
  )
)

unmatched_map_names <- map_join_audit |>
  dplyr::filter(
    map_status == "Unmatched"
  )

readr::write_csv(
  unmatched_map_names,
  file.path(
    supplementary_dir,
    "unmatched_map_names.csv"
  )
)

matched_membership_states <- mapped |>
  sf::st_drop_geometry() |>
  dplyr::filter(
    map_status == "Matched"
  ) |>
  dplyr::distinct(
    membership_state
  ) |>
  dplyr::pull(
    membership_state
  )

membership_not_mapped <- setdiff(
  cluster_membership$membership_state,
  matched_membership_states
)

if (nrow(unmatched_map_names) > 0L) {
  warning(
    nrow(unmatched_map_names),
    " non-disputed boundary unit(s) remain unmatched. Review:\n",
    file.path(
      supplementary_dir,
      "unmatched_map_names.csv"
    ),
    call. = FALSE
  )
}

if (length(membership_not_mapped) > 0L) {
  warning(
    "The following clustered States/UTs were not mapped:\n",
    paste(membership_not_mapped, collapse = ", "),
    call. = FALSE
  )
}

# -------------------------------------------------------------------------
# 6. Prepare map categories
# -------------------------------------------------------------------------

mapped <- mapped |>
  dplyr::mutate(
    plot_category = dplyr::case_when(
      map_status == "Matched" ~ as.character(cluster_label),

      map_status == "Excluded from analysis" ~
        "Manipur (excluded)",

      map_status == "Inter-state disputed polygon" ~
        "Inter-state boundary",

      TRUE ~ NA_character_
    ),

    plot_category = factor(
      plot_category,
      levels = c(
        "Behavioural Risk Transition",
        "Undernutrition Transition",
        "Advanced Health Transition",
        "Manipur (excluded)",
        "Inter-state boundary"
      )
    )
  )

map_colours <- c(
  "Behavioural Risk Transition" = "#D55E00",
  "Undernutrition Transition"   = "#0072B2",
  "Advanced Health Transition" = "#009E73",
  "Manipur (excluded)"          = "#D9D9D9",
  "Inter-state boundary"        = "#AFAFAF"
)

# -------------------------------------------------------------------------
# 7. Create final publication-ready map
# -------------------------------------------------------------------------

p_map <- ggplot2::ggplot(mapped) +

  ggplot2::geom_sf(
    ggplot2::aes(fill = plot_category),
    colour = "grey30",
    linewidth = 0.30
  ) +

  ggplot2::scale_fill_manual(
    values = map_colours,
    breaks = c(
      "Behavioural Risk Transition",
      "Undernutrition Transition",
      "Advanced Health Transition",
      "Manipur (excluded)",
      "Inter-state boundary"
    ),
    drop = TRUE,
    na.value = "#F2F2F2"
  ) +

  ggplot2::coord_sf(
    datum = NA,
    expand = FALSE
  ) +

  ggplot2::labs(
    title = paste(
      "Health-transition clusters among Indian States",
      "and Union Territories"
    ),

    subtitle = paste(
      "Clusters derived using principal component analysis and",
      "k-means clustering of 30 NFHS-6 health indicators"
    ),

    fill = "Health-transition cluster",

    caption = paste0(
      "Manipur was not covered by NFHS-6."
    )
  ) +

  ggplot2::theme_void(
    base_size = 11
  ) +

  ggplot2::theme(

    # Title
    plot.title = ggplot2::element_text(
      face = "bold",
      size = 15,
      colour = "black",
      hjust = 0.5,
      margin = ggplot2::margin(
        b = 3
      )
    ),

    # Subtitle
    plot.subtitle = ggplot2::element_text(
      face = "plain",
      size = 10.5,
      colour = "black",
      hjust = 0.5,
      lineheight = 1.05,
      margin = ggplot2::margin(
        b = 5
      )
    ),

    # Footnote
    plot.caption = ggplot2::element_text(
      size = 7.5,
      colour = "black",
      hjust = 0.5,
      lineheight = 1.10,
      margin = ggplot2::margin(
        t = 5
      )
    ),

    # Legend
    legend.position = "bottom",
    legend.direction = "horizontal",

    legend.title = ggplot2::element_text(
      face = "bold",
      size = 11,
      colour = "black",
      hjust = 0.5
    ),

    legend.text = ggplot2::element_text(
      size = 8.8,
      colour = "black"
    ),

    legend.key.height = grid::unit(
      0.40,
      "cm"
    ),

    legend.key.width = grid::unit(
      0.62,
      "cm"
    ),

    legend.spacing.x = grid::unit(
      0.16,
      "cm"
    ),

    legend.spacing.y = grid::unit(
      0.05,
      "cm"
    ),

    legend.box.spacing = grid::unit(
      0.05,
      "cm"
    ),

    legend.margin = ggplot2::margin(
      t = 0,
      r = 0,
      b = 0,
      l = 0
    ),

    # Reduce unused outer whitespace
    plot.margin = ggplot2::margin(
      t = 7,
      r = 9,
      b = 5,
      l = 9
    )
  ) +

  ggplot2::guides(
    fill = ggplot2::guide_legend(
      title.position = "top",
      title.hjust = 0.5,
      nrow = 2,
      byrow = TRUE,

      override.aes = list(
        colour = "grey35",
        linewidth = 0.25
      )
    )
  )

# Display in RStudio
print(p_map)

# -------------------------------------------------------------------------
# 8. Export final map
# -------------------------------------------------------------------------

png_path <- file.path(
  map_dir,
  "india_health_transition_clusters.png"
)

pdf_path <- file.path(
  map_dir,
  "india_health_transition_clusters.pdf"
)

tiff_path <- file.path(
  map_dir,
  "india_health_transition_clusters.tiff"
)

# High-resolution PNG
ggplot2::ggsave(
  filename = png_path,
  plot = p_map,
  width = 8,
  height = 8.5,
  units = "in",
  dpi = 600,
  bg = "white"
)

# Vector PDF
ggplot2::ggsave(
  filename = pdf_path,
  plot = p_map,
  width = 8,
  height = 8.5,
  units = "in",
  device = grDevices::cairo_pdf,
  bg = "white"
)

# Journal-quality TIFF
ggplot2::ggsave(
  filename = tiff_path,
  plot = p_map,
  width = 8,
  height = 8.5,
  units = "in",
  dpi = 600,
  compression = "lzw",
  bg = "white"
)
# -------------------------------------------------------------------------
# 9. Completion summary
# -------------------------------------------------------------------------

message(
  "\nCluster mapping complete.",
  "\nBoundary file: ",
  basename(boundary_path),
  "\nBoundary polygons: ",
  nrow(mapped),
  "\nClustered States/UTs: ",
  nrow(cluster_membership),
  "\nMatched clustered States/UTs: ",
  length(matched_membership_states),
  "\nUnmatched non-disputed units: ",
  nrow(unmatched_map_names),
  "\nInter-state disputed polygons retained: ",
  sum(
    mapped$map_status == "Inter-state disputed polygon",
    na.rm = TRUE
  ),
  "\n\nOutputs:",
  "\n  ",
  png_path,
  "\n  ",
  pdf_path,
  "\n  ",
  tiff_path,
  "\n  ",
  file.path(
    supplementary_dir,
    "map_join_audit.csv"
  ),
  "\n  ",
  file.path(
    supplementary_dir,
    "unmatched_map_names.csv"
  ),
  "\n  ",
  file.path(
    processed_dir,
    "cluster_map_data.rds"
  )
)
