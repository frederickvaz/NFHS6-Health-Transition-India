# Compare fresh CSV results against the frozen project outputs.
# Strict tolerances: any mismatch requires investigation before publication.
local({
  if (!requireNamespace("readr", quietly = TRUE)) stop("Install readr.")
  ref_root <- "reference_results"
  ref_paths <- list.files(ref_root, pattern = "[.]csv$", recursive = TRUE)
  stopifnot(length(ref_paths) > 0L)
  records <- lapply(ref_paths, function(rel) {
    ref <- file.path(ref_root, rel); generated <- file.path("outputs", rel)
    detail <- "Match"
    if (!file.exists(generated)) {
      detail <- "Generated file missing"
    } else {
      detail <- tryCatch({
        a <- as.data.frame(readr::read_csv(ref, show_col_types = FALSE, name_repair = "minimal"))
        b <- as.data.frame(readr::read_csv(generated, show_col_types = FALSE, name_repair = "minimal"))
        result <- all.equal(a, b, tolerance = 1e-7, check.attributes = FALSE)
        if (isTRUE(result) && identical(names(a), names(b))) "Match"
        else paste(c(if (!identical(names(a), names(b))) "Column names differ", if (!isTRUE(result)) result), collapse = "; ")
      }, error = function(e) conditionMessage(e))
    }
    data.frame(file = rel, status = if (identical(detail, "Match")) "PASS" else "REVIEW", detail = detail)
  })
  checks <- do.call(rbind, records)
  dir.create("logs", showWarnings = FALSE)
  write.csv(checks, "logs/reference_comparison.csv", row.names = FALSE)
  print(checks[, c("file", "status")], row.names = FALSE)
  if (any(checks$status != "PASS")) {
    stop("One or more reference comparisons require review. See logs/reference_comparison.csv.", call. = FALSE)
  }
  message("All ", nrow(checks), " reference CSV comparisons passed.")
})
