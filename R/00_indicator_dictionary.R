# R/00_indicator_dictionary.R ---------------------------------------------
# Shared dictionary functions for manuscript and supplementary outputs.
# Reads data/reference/indicator_dictionary_v2.csv

required_dictionary_packages <- c("dplyr", "readr", "stringr", "tidyr", "here")
missing_dictionary_packages <- required_dictionary_packages[
  !vapply(required_dictionary_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_dictionary_packages) > 0L) {
  stop("Install: ", paste(missing_dictionary_packages, collapse = ", "), call. = FALSE)
}

dictionary_candidates <- c(
  here::here("data", "reference", "indicator_dictionary_v2.csv"),
  here::here("data", "reference", "indicator_dictionary.csv")
)
dictionary_path <- dictionary_candidates[file.exists(dictionary_candidates)][1]

if (is.na(dictionary_path)) {
  stop(
    "Indicator dictionary not found. Expected data/reference/indicator_dictionary_v2.csv",
    call. = FALSE
  )
}

indicator_dictionary <- readr::read_csv(
  dictionary_path,
  show_col_types = FALSE,
  locale = readr::locale(encoding = "UTF-8")
)

required_dictionary_columns <- c(
  "variable_name",
  "factsheet_number",
  "official_nfhs6_indicator",
  "publication_label",
  "figure_label",
  "domain",
  "unit",
  "higher_value_indicates"
)

missing_dictionary_columns <- setdiff(
  required_dictionary_columns,
  names(indicator_dictionary)
)

if (length(missing_dictionary_columns) > 0L) {
  stop(
    "Dictionary is missing required columns: ",
    paste(missing_dictionary_columns, collapse = ", "),
    call. = FALSE
  )
}

if (anyDuplicated(indicator_dictionary$variable_name)) {
  stop("Duplicate variable_name values found in indicator dictionary.", call. = FALSE)
}

if (any(is.na(indicator_dictionary$publication_label)) ||
    any(indicator_dictionary$publication_label == "")) {
  stop("Missing publication labels found in indicator dictionary.", call. = FALSE)
}

if (any(is.na(indicator_dictionary$figure_label)) ||
    any(indicator_dictionary$figure_label == "")) {
  stop("Missing figure labels found in indicator dictionary.", call. = FALSE)
}

indicator_dictionary <- indicator_dictionary |>
  dplyr::mutate(
    variable_name = as.character(variable_name),
    factsheet_number = as.integer(factsheet_number),
    indicator_direction = dplyr::case_when(
      stringr::str_detect(
        stringr::str_to_lower(higher_value_indicates),
        "worse|higher risk"
      ) ~ "Adverse",
      stringr::str_detect(
        stringr::str_to_lower(higher_value_indicates),
        "better|greater coverage"
      ) ~ "Favourable",
      TRUE ~ "Neutral"
    ),
    direction_order = dplyr::case_match(
      indicator_direction,
      "Favourable" ~ 1L,
      "Adverse" ~ 2L,
      "Neutral" ~ 3L,
      .default = 9L
    ),
    domain_order = dplyr::case_match(
      domain,
      "Health system access" ~ 1L,
      "Social development" ~ 2L,
      "Digital inclusion" ~ 3L,
      "Financial inclusion" ~ 4L,
      "Women's empowerment" ~ 5L,
      "Fertility" ~ 6L,
      "Family planning" ~ 7L,
      "Maternal health" ~ 8L,
      "Child health" ~ 9L,
      "Child feeding" ~ 10L,
      "Child nutrition" ~ 11L,
      "Adult nutrition" ~ 12L,
      "Non-communicable disease risk" ~ 13L,
      "Behavioural risk" ~ 14L,
      .default = 99L
    )
  )

normalise_variable_key <- function(x) {
  x |>
    as.character() |>
    stringr::str_squish() |>
    stringr::str_replace_all("[[:space:]]+", "_")
}

strip_fact_sheet_number <- function(x) {
  stringr::str_remove(
    stringr::str_squish(as.character(x)),
    "\\s+[0-9]{1,3}$"
  )
}

dictionary_label <- function(x, label_type = c("publication", "figure")) {
  label_type <- match.arg(label_type)
  key <- normalise_variable_key(x)
  label_col <- if (label_type == "publication") {
    "publication_label"
  } else {
    "figure_label"
  }

  matched <- indicator_dictionary[[label_col]][
    match(key, indicator_dictionary$variable_name)
  ]

  unmatched <- is.na(matched)

  if (any(unmatched)) {
    stripped <- strip_fact_sheet_number(x[unmatched])

    candidates <- c(
      indicator_dictionary$publication_label,
      indicator_dictionary$figure_label,
      strip_fact_sheet_number(indicator_dictionary$variable_name)
    )

    candidate_labels <- rep(
      indicator_dictionary[[label_col]],
      3
    )

    matched[unmatched] <- candidate_labels[
      match(
        stringr::str_to_lower(stripped),
        stringr::str_to_lower(candidates)
      )
    ]
  }

  dplyr::coalesce(matched, strip_fact_sheet_number(x))
}

cluster_name_map <- c(
  "1" = "Behavioural Risk Transition",
  "2" = "Undernutrition Transition",
  "3" = "Advanced Health Transition"
)
