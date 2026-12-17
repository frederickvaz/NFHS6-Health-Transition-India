# R/04_data_audit.R -------------------------------------------------------
# Missingness, descriptive statistics and range checks.

source(here::here("R", "03_preprocessing.R"))
indicator_vars <- setdiff(names(nfhs_clean), c(IDENTIFIER_VARS,
  "missing_indicator_count", "missing_indicator_percent", "complete_all_indicators"))

dataset_overview <- tibble::tibble(
  item = c("Geographic units", "Indicator variables", "Complete units",
           "Units with missing data", "Total missing indicator cells"),
  value = c(nrow(nfhs_clean), length(indicator_vars),
            sum(nfhs_clean$complete_all_indicators),
            sum(!nfhs_clean$complete_all_indicators),
            sum(is.na(nfhs_clean[indicator_vars])))
)

missing_by_state <- nfhs_clean |>
  dplyr::select(State, Region, missing_indicator_count,
                missing_indicator_percent, complete_all_indicators) |>
  dplyr::arrange(dplyr::desc(missing_indicator_count), State)

missing_by_indicator <- purrr::map_dfr(indicator_vars, function(v) {
  x <- nfhs_clean[[v]]
  tibble::tibble(variable = v, missing_n = sum(is.na(x)),
                 missing_percent = 100 * mean(is.na(x)),
                 non_missing_n = sum(!is.na(x)))
}) |>
  dplyr::arrange(dplyr::desc(missing_n), variable)

descriptive_statistics <- purrr::map_dfr(indicator_vars, function(v) {
  x <- nfhs_clean[[v]]
  tibble::tibble(variable = v, n = sum(!is.na(x)), missing_n = sum(is.na(x)),
                 mean = mean(x, na.rm = TRUE), sd = stats::sd(x, na.rm = TRUE),
                 median = stats::median(x, na.rm = TRUE),
                 q1 = stats::quantile(x, .25, na.rm = TRUE, names = FALSE),
                 q3 = stats::quantile(x, .75, na.rm = TRUE, names = FALSE),
                 minimum = min(x, na.rm = TRUE), maximum = max(x, na.rm = TRUE))
})

range_check <- purrr::map_dfr(indicator_vars, function(v) {
  x <- nfhs_clean[[v]]
  expected_max <- if (v == "TFR_18") 10 else 100
  tibble::tibble(variable = v,
                 below_expected_n = sum(x < 0, na.rm = TRUE),
                 above_expected_n = sum(x > expected_max, na.rm = TRUE),
                 observed_min = min(x, na.rm = TRUE),
                 observed_max = max(x, na.rm = TRUE),
                 passes_range_check = below_expected_n == 0L & above_expected_n == 0L)
})

readr::write_csv(dataset_overview, here::here("outputs", "tables", "dataset_overview.csv"))
readr::write_csv(missing_by_state, here::here("outputs", "tables", "missingness_by_state.csv"))
readr::write_csv(missing_by_indicator, here::here("outputs", "tables", "missingness_by_indicator.csv"))
readr::write_csv(descriptive_statistics, here::here("outputs", "tables", "descriptive_statistics.csv"))
readr::write_csv(range_check, here::here("outputs", "tables", "range_check.csv"))

p_missing <- ggplot2::ggplot(missing_by_state,
  ggplot2::aes(stats::reorder(State, missing_indicator_count), missing_indicator_count)) +
  ggplot2::geom_col() + ggplot2::coord_flip() +
  ggplot2::labs(title = "Missing NFHS-6 indicators by State/UT", x = NULL,
                y = "Number of missing indicators")
ggplot2::ggsave(here::here("outputs", "figures", "missingness_by_state.png"),
                p_missing, width = 8, height = 9, dpi = 300)

sink(here::here("logs", "initial_data_audit.txt"))
cat("NFHS-6 Health Transition Project: Initial Data Audit\n")
cat("Generated:", format(Sys.time()), "\n\n")
print(dataset_overview)
cat("\nIndicators with missing values:\n"); print(dplyr::filter(missing_by_indicator, missing_n > 0))
cat("\nStates/UTs with missing values:\n"); print(dplyr::filter(missing_by_state, missing_indicator_count > 0))
cat("\nRange-check failures:\n"); print(dplyr::filter(range_check, !passes_range_check))
cat("\nSession information:\n"); print(sessionInfo())
sink()
message("Data audit complete.")
