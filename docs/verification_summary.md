# Reproducibility verification

**Verification record: 17 December 2026.** The author ran the cleaned project from a separate local copy using R 4.6.1 (2026-06-24 ucrt) and confirmed the statistical pipeline completed. The uploaded project contains the successful reference-comparison report and the exact package lockfile produced after this run.

| Check | Result |
|---|---|
| Statistical pipeline (author-run) | Completed |
| Reference-result comparisons (author-run) | 24 / 24 PASS; see reference_comparison.csv |
| Independent file-level comparison of regenerated and reference CSVs in the uploaded ZIP | 24 / 24 matched |
| R version | 4.6.1 |
| Lockfile | 207 package records; 27 direct/capture package versions agree with package_versions.csv (normalising hyphen/dot version separators) |
| Input checksums | Both workbook and dictionary match the original release-candidate checksums |
| Spatial input checksums | All seven original boundary-file checksums match the author-uploaded spatial files |
| Map | Author confirmed successful generation; map PDF, PNG and TIFF present in the uploaded local project |
| Public archive | Third-party spatial files and generated artifacts excluded; original R scripts, input files, reference CSVs and lockfile retained unchanged |

The package is prepared from the author's verified files without refitting the analysis. The file-level comparison is not an independent R pipeline execution. Restoring the lockfile in another machine's clean environment and checking platform-specific rendering remain useful additional reproducibility tests. The authoritative outputs are the archived reference CSVs; do not change them to mask discrepancies.
