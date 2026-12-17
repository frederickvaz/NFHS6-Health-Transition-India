# Run from the project root in the intended analysis environment.
# Does not install packages, refit analyses or write a lockfile by default.
source("R/01_setup.R", encoding = "UTF-8")
nfhs_make_folders()
pkgs <- c(nfhs_all_packages, "renv")
versions <- vapply(pkgs, function(p) {
  if (requireNamespace(p, quietly = TRUE)) as.character(utils::packageVersion(p)) else NA_character_
}, character(1))
write.csv(data.frame(package = pkgs, version = unname(versions)),
          "logs/package_versions.csv", row.names = FALSE)
capture.output(sessionInfo(), file = "logs/session_info.txt")
# Only if explicitly requested by the author, record the installed versions.
# This is a snapshot of the current session's libraries, not reconstructed historical versions.
if (identical(Sys.getenv("NFHS6_WRITE_LOCKFILE"), "1")) {
  if (anyNA(versions[pkgs %in% nfhs_all_packages])) stop("All project packages including sf must be installed before creating the lock.")
  if (!requireNamespace("renv", quietly = TRUE)) stop("Install renv first.")
  renv::snapshot(project = getwd(), library = .libPaths(), packages = c(nfhs_all_packages, "renv"), prompt = FALSE)
  stopifnot(file.exists("renv.lock"))
  message("Created renv.lock from the current environment. Review and retain only after reference checks pass.")
}
