# R/03_preprocessing.R ----------------------------------------------------
# Type conversion and validation only. No imputation, scaling or exclusions.

source(here::here("R", "02_import.R"))

missing_identifiers <- setdiff(IDENTIFIER_VARS, names(nfhs_raw))
if (length(missing_identifiers) > 0L) {
  stop("Missing identifier column(s): ", paste(missing_identifiers, collapse = ", "))
}

nfhs_clean <- nfhs_raw |>
  dplyr::mutate(
    State = stringr::str_squish(as.character(State)),
    Region = stringr::str_squish(as.character(Region))
  ) |>
  dplyr::filter(!is.na(State), State != "")

if (anyDuplicated(nfhs_clean$State)) {
  duplicate_names <- unique(nfhs_clean$State[duplicated(nfhs_clean$State)])
  stop("Duplicate State/UT names: ", paste(duplicate_names, collapse = ", "))
}

indicator_vars <- setdiff(names(nfhs_clean), IDENTIFIER_VARS)

conversion_report <- purrr::map_dfr(indicator_vars, function(v) {
  original <- nfhs_clean[[v]]
  converted <- suppressWarnings(as.numeric(original))
  tibble::tibble(
    variable = v,
    original_class = paste(class(original), collapse = "/"),
    newly_missing_after_conversion = sum(is.na(converted) & !is.na(original))
  )
})

if (any(conversion_report$newly_missing_after_conversion > 0L)) {
  print(dplyr::filter(conversion_report, newly_missing_after_conversion > 0L))
  stop("Unexpected non-numeric values remain. Review conversion_report above.")
}

nfhs_clean <- nfhs_clean |>
  dplyr::mutate(dplyr::across(dplyr::all_of(indicator_vars), as.numeric)) |>
  dplyr::mutate(
    Region = factor(Region, levels = REGION_LEVELS),
    missing_indicator_count = rowSums(is.na(dplyr::pick(dplyr::all_of(indicator_vars)))),
    missing_indicator_percent = 100 * missing_indicator_count / length(indicator_vars),
    complete_all_indicators = missing_indicator_count == 0L
  )

unknown_regions <- unique(as.character(nfhs_clean$Region[is.na(nfhs_clean$Region)]))
if (any(is.na(nfhs_clean$Region))) {
  warning("One or more Region values did not match REGION_LEVELS. Review source data.")
}

saveRDS(nfhs_clean, here::here("data", "processed", "nfhs_clean.rds"))
readr::write_csv(conversion_report,
                 here::here("outputs", "supplementary", "conversion_report.csv"))
message("Preprocessing complete; raw values were not imputed or standardized.")
