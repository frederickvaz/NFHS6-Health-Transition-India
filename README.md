# Mapping Health Transition in India
### An Ecological Analysis of NFHS-6 State-Level Indicators
# NFHS-6 Health Transition India

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25331650.svg)](https://doi.org/10.5281/zenodo.25331650)

**Version 1.0.0 — verified reproducibility package, prepared for GitHub and Zenodo deposition.** 

The author ran the cleaned statistical pipeline in R 4.6.1. All 24 reference-result comparisons passed. The included `renv.lock` records 207 packages, including dependencies; the author also successfully generated the optional map using the original external boundary files. See [verification report](docs/reference_comparison.csv) and [verification summary](docs/verification_summary.md).

This RStudio project accompanies an exploratory cross-sectional ecological analysis of 30 NFHS-6 indicators across 35 Indian states and Union Territories (Manipur not represented). It uses principal component analysis (PCA), unsupervised clustering, stability and sensitivity assessments, and descriptive profiling.

## Quick start

1. Extract the archive to a new local folder with a short path (e.g. `C:/NFHS6-release`). Keep the original working project intact.
2. Open `NFHS6_Health_Transition.Rproj` in RStudio. Restart R; use UTF-8 encoding.
3. Restore the supplied `renv.lock` or use an existing environment with matching R and package versions, as described below.
4. Run the full statistical pipeline from the project root in a fresh extracted copy:

```r
source("run_full_pipeline.R")
```

Or from a terminal at the project root: `Rscript run_full_pipeline.R`. This runs the original analytical scripts with their saved defaults, generates outputs, and checks newly generated CSVs against frozen reference results. It can take substantial time owing to bootstrap resampling. Failed stages stop execution. The default run does not require a map.

### R dependencies and environment

The verified execution environment was R 4.6.1 (Windows x64, ucrt), with psych 2.6.9, cluster 2.1.8.2, fpc 2.2-15 and mclust 6.1.4. The full dependency lockfile (`renv.lock`) includes 207 packages, including transitive dependencies. See [package versions](docs/package_versions.csv), [session information](docs/session_info.txt) and the [reference comparison](docs/reference_comparison.csv). The July 2026 session record in `docs/historical_session_info_2026-07-29.txt` is retained for historical provenance; it is not the final execution environment.

On a new machine, use R 4.6.1 and restore the supplied lockfile, rather than installing unconstrained latest versions. Open the RStudio project in a fresh local copy and run:

```r
if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv")
renv::activate()
```

If activation restarts R, then wait for the new session and run the following from the same project root:

```r
renv::restore()
source("run_full_pipeline.R")
```

Activation ensures that new R processes launched by the pipeline also use the project library. Restoring requires package access; platform-specific system libraries may be needed, particularly for `sf` (GDAL, GEOS, PROJ) and document/graphics packages. Verify the restored environment with the 24 reference comparisons. The author has verified the full analysis using the captured versions; a separate restoration on a new machine has not yet been independently tested. Do not replace the archived lockfile with a newer snapshot merely to avoid restore errors.

If you already have the exact package versions installed, the `run_full_pipeline.R` script checks dependencies without automatically upgrading them. `capture_environment.R` can record the executing environment. RStudio session caches, installed libraries, and generated files remain local. Word exports use Arial; visually inspect their rendering.

## Execution sequence

| Stage | Script(s) | Purpose |
|---|---|---|
| Setup | 01 | Package preflight and folders |
| Input and analytical pipeline | 08 (automatically sources 07 → 06 → 05 → 04 → 03 → 02 → 00_config) | Import, preprocessing, audit, EDA, indicator assessment, PCA, candidate clustering |
| Stability and sensitivity | 09, 09A | Corrected bootstrap validation and two-PC sensitivity |
| Profile and interpretation | 10, 11 | Cluster membership, descriptive profiles, PCA plots |
| Optional map | 12 | State/UT map with exact author-supplied boundary |
| Reporting | 07A, 13, 14A, 14B, 14E, 14F, 14H, 14G, 14D | PCA retention clarification, main/supplementary tables and figures, final appendix, audit |
| Optional combined main document | 15 | Main tables, PCA plot and map in Word |
| Reference checks | check_reference_results.R | Compare fresh output CSVs to archived result values and labels |

The 07A script runs *after* 09A, because it reads the two-PC sensitivity summary. The 14H script runs *before* 14G, which consumes its validation tables. The old 14C exporter was superseded and is omitted. The 99 reporting orchestrator is updated accordingly; no analytical algorithms or constants are changed. `source("R/99_build_submission.R")` can rebuild reporting from already regenerated analytical files.

For **Figure 2 and the combined main Word document**, follow `data/spatial/README.md` to obtain and locally place the authorised matching boundary files. Then either set `Sys.setenv(NFHS6_INCLUDE_MAP = "1")` before the full run, or rerun reporting only with `source("R/99_build_submission.R")` after setting the flag. From a terminal use `Rscript run_full_pipeline.R --with-map` for the full run. The boundary geometry, companion files and generated maps are intentionally not included. Obtain the exact files separately from the source documented in [data/spatial/README.md](data/spatial/README.md).

## Analysis decisions and expected results

- 35 geographic units, 30 indicators, two missing observations, median imputation; standardisation without reverse coding. High correlation was a flag (absolute Pearson r ≥0.85), not an automatic exclusion rule.
- Parallel analysis retained two PCs using the saved quantile-based recommendation, while comparison with simulated mean eigenvalues retained three. The primary clustering used three PCs (61.162% cumulative variance). The quantile curve was not reconstructed retrospectively.
- Three-cluster k-means reference solution: cluster sizes 5, 12, 18. Cluster names: Behavioural Risk Transition, Undernutrition Transition, Advanced Health Transition.
- Mean silhouette 0.373. Corrected cluster-specific bootstrap Jaccard 0.748, 0.828, 0.862; mean 0.813 (1000 resamples).
- ARI: PAM 0.322, Ward.D2 0.675; 5-PC, 7-PC and full-indicator k-means 1.000. Two-PC sensitivity ARI 0.547, 29/35 matching assignments.
- Five of six original validation criteria were met (moderate support). Results are exploratory; profiles are not a definitive developmental hierarchy.

The frozen CSVs in `reference_results/` record these archived results. These are comparison targets only, not inputs. If a comparison fails, investigate differences in software versions, random-number behaviour, numerical libraries, PCA signs and label alignment before changing any code or data. The author verified this wrapper in a separate clean project copy: all 24 reference CSV comparisons passed. A subsequent packaging audit independently compared the supplied regenerated CSVs to the frozen targets; all 24 matched. This does not constitute an independent fresh R/renv restoration on different hardware.

## Generated outputs

- `outputs/tables/`: statistical results and validation
- `outputs/figures/`: diagnostic and PCA figures
- `outputs/manuscript/tables/`: main manuscript CSVs and table Word export
- `outputs/manuscript/supplementary/Supplementary_appendix_final.docx`: complete supplementary appendix
- `outputs/indicator_documentation/`, `outputs/pca2_publication/`, `outputs/pca_reporting/`: supplementary material
- `outputs/maps/`, `outputs/manuscript/NFHS6_Main_Tables_and_Figures.docx`: optional map-enabled pathway
- `logs/reference_comparison.csv`: reference result comparison
- `logs/package_versions.csv` and `logs/session_info.txt`: execution environment


## Data, licence and citation

The data comprise curated aggregate indicators from the official NFHS-6
(2023–24) India and state/UT fact sheets (IIPS, 2026). The author
confirmed redistribution permission for the curated analytical workbook.
See [data provenance and reuse](data/README.md) for official source URLs,
citation, and rights information. No individual-level survey records
are included.

The original R software is released under the [MIT licence](LICENSE).
This code licence does not apply to third-party source data, fact-sheet
text or boundary geometry. The optional external boundary files are
attributed in [data/spatial/README.md](data/spatial/README.md) and are
not redistributed.

### Citation and permanent archive

The verified reproducibility package, including the R scripts,
analytical dataset, indicator dictionary, computational environment
specifications and reference results, has been permanently archived
on Zenodo.

**Recommended citation:**

Vaz F. Mapping Health Transition in India: An Ecological Analysis of
NFHS-6 State-Level Indicators — R code and analytical data.
Version v1.0.0. Zenodo; 2026.
https://doi.org/10.5281/zenodo.25331651

- [Version-specific DOI (v1.0.0)](https://doi.org/10.5281/zenodo.25331651)
- [Concept DOI (all versions)](https://doi.org/10.5281/zenodo.25331650)
- [GitHub release v1.0.0](https://github.com/frederickvaz/NFHS6-Health-Transition-India/releases/tag/v1.0.0)

For scientific reproducibility, cite the version-specific DOI
corresponding to the release used in the analysis.

Machine-readable citation metadata are provided in [CITATION.cff](CITATION.cff).
The `.zenodo.json` file provides archival metadata and documents the
separate data rights.

See the [release checklist](docs/RELEASE_CHECKLIST.md) for information
on the GitHub and Zenodo deposition workflow.
