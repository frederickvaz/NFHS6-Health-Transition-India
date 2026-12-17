# R/00_config.R -----------------------------------------------------------
# Project-wide settings. This script does not install packages or alter data.

set.seed(2026)
options(stringsAsFactors = FALSE, scipen = 999, dplyr.summarise.inform = FALSE)

PROJECT_SEED <- 2026L
RAW_WORKBOOK <- here::here("data", "raw", "NFHS6_Master_Dataset.xlsx")
RAW_SHEET <- "NFHS6_State_Indicators"
METADATA_SHEET <- "Metadata"
PAPER_USE_SHEET <- "Paper_Use"

IDENTIFIER_VARS <- c("State", "Region")
MISSING_CODES <- c("", "*", "NA", "N/A", "na", "n/a")
HIGH_CORRELATION_CUTOFF <- 0.85
CLUSTER_K_RANGE <- 2:6
BOOTSTRAP_REPLICATIONS <- 500L

REGION_LEVELS <- c("North", "Central", "East", "West", "South", "Northeast")

if (requireNamespace("ggplot2", quietly = TRUE)) {
  ggplot2::theme_set(
    ggplot2::theme_bw(base_size = 11) +
      ggplot2::theme(
        plot.title.position = "plot",
        panel.grid.minor = ggplot2::element_blank()
      )
  )
}
