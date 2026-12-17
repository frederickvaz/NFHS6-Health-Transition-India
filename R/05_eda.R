# R/05_eda.R --------------------------------------------------------------
# Exploratory distributions and regional summaries.

source(here::here("R", "04_data_audit.R"))

long_data <- nfhs_clean |>
  dplyr::select(dplyr::all_of(c(IDENTIFIER_VARS, indicator_vars))) |>
  tidyr::pivot_longer(dplyr::all_of(indicator_vars), names_to = "variable", values_to = "value")

regional_summary <- long_data |>
  dplyr::group_by(Region, variable) |>
  dplyr::summarise(n = sum(!is.na(value)), mean = mean(value, na.rm = TRUE),
                   sd = stats::sd(value, na.rm = TRUE),
                   median = stats::median(value, na.rm = TRUE), .groups = "drop")
readr::write_csv(regional_summary, here::here("outputs", "tables", "regional_summary.csv"))

p_hist <- ggplot2::ggplot(long_data, ggplot2::aes(value)) +
  ggplot2::geom_histogram(bins = 10, na.rm = TRUE) +
  ggplot2::facet_wrap(~ variable, scales = "free", ncol = 4) +
  ggplot2::labs(title = "Distributions of NFHS-6 indicators", x = NULL, y = "Count")
ggplot2::ggsave(here::here("outputs", "figures", "indicator_histograms.png"),
                p_hist, width = 14, height = 18, dpi = 300)

p_box <- ggplot2::ggplot(long_data, ggplot2::aes(x = "", y = value)) +
  ggplot2::geom_boxplot(na.rm = TRUE) +
  ggplot2::facet_wrap(~ variable, scales = "free", ncol = 4) +
  ggplot2::labs(title = "Boxplots of NFHS-6 indicators", x = NULL, y = NULL) +
  ggplot2::theme(axis.text.x = ggplot2::element_blank(), axis.ticks.x = ggplot2::element_blank())
ggplot2::ggsave(here::here("outputs", "figures", "indicator_boxplots.png"),
                p_box, width = 14, height = 18, dpi = 300)
message("EDA outputs complete.")
