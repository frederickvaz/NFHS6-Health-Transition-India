# R/02_import.R -----------------------------------------------------------
# Import the untouched Excel workbook and its supporting sheets.

source(here::here("R", "00_config.R"))

if (!file.exists(RAW_WORKBOOK)) stop("Raw workbook not found: ", RAW_WORKBOOK)

available_sheets <- readxl::excel_sheets(RAW_WORKBOOK)
expected_sheets <- c(RAW_SHEET, METADATA_SHEET, PAPER_USE_SHEET)
missing_sheets <- setdiff(expected_sheets, available_sheets)
if (length(missing_sheets) > 0L) {
  stop("Missing expected worksheet(s): ", paste(missing_sheets, collapse = ", "))
}

nfhs_raw <- readxl::read_excel(
  RAW_WORKBOOK, sheet = RAW_SHEET, na = MISSING_CODES,
  .name_repair = "minimal"
)
metadata_raw <- readxl::read_excel(
  RAW_WORKBOOK, sheet = METADATA_SHEET, na = MISSING_CODES,
  .name_repair = "minimal"
)
paper_use_raw <- readxl::read_excel(
  RAW_WORKBOOK, sheet = PAPER_USE_SHEET, na = MISSING_CODES,
  .name_repair = "minimal"
)

saveRDS(nfhs_raw, here::here("data", "processed", "nfhs_raw.rds"))
saveRDS(metadata_raw, here::here("data", "processed", "metadata_raw.rds"))
saveRDS(paper_use_raw, here::here("data", "processed", "paper_use_raw.rds"))

message("Imported ", nrow(nfhs_raw), " geographic units and ",
        ncol(nfhs_raw) - length(IDENTIFIER_VARS), " indicator columns.")
