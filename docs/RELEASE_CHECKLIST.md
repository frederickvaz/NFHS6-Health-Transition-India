# Release checklist — v1.0.0

## Completed

- [x] Final R code and 30-indicator NFHS-6 workbook retained without changes to analysis.
- [x] Author reran the complete cleaned statistical pipeline.
- [x] All 24 reference-result comparisons passed; report preserved in docs.
- [x] R 4.6.1, key package versions, session information and genuine renv.lock verified.
- [x] Author generated the optional map; exact input file checksums confirmed.
- [x] Author confirmed the NFHS-6 curated analytical workbook may be redistributed; official IIPS/NHM sources and separate data-rights information documented.
- [x] Author approved MIT licensing of the original R code.
- [x] Boundary source confirmed as Anuj Tiwari's January 2020 GitHub shapefile repository; geometry excluded because explicit redistribution licence was not identified.
- [x] Final deposition copy excludes local caches, generated outputs, logs, processed RDS, and third-party geography.

## GitHub and Zenodo — remaining steps

1. Open this clean folder as a separate RStudio project (or use the Git terminal in its root). Do not upload the ZIP itself as a repository file.
2. Create an empty **private** GitHub repository named `NFHS6-Health-Transition-India` (do not initialise with a new README, licence or gitignore).
3. In the local project terminal, initialise Git and review the staged file list before the first commit. Check that `renv.lock`, `LICENSE`, `README.md`, `CITATION.cff`, `.zenodo.json`, `R/`, the workbook, dictionary and the reference results are included, and that no third-party boundary files or generated output folders are staged.
4. Confirm all software creators, affiliation, ORCID (if available), and any co-author permissions. Add the actual repository URL to CITATION.cff if desired. The repository currently records Frederick Vaz; do not invent or omit any contributor.
5. When ready to disclose the manuscript-associated code and data, approve changing the GitHub repository to public. Connect your GitHub account to Zenodo, synchronise repositories and enable this one **before** creating a GitHub release. Publish tag `v1.0.0`.
6. Check the resulting Zenodo record: archive contents, title, creators, affiliations, resource type, funding where applicable, and linked identifiers. The MIT licence describes original software only; ensure the deposit's rights statement clearly distinguishes the separately sourced aggregate NFHS data, and does not suggest the code licence covers third-party data. The boundary geometry is excluded. Add ORCID if available.
7. Copy the version-specific DOI into the README/citation and manuscript data/code availability statement after Zenodo has actually created it. Do not invent a DOI or alter the frozen release. Consider a later release for changes; use the exact archived version DOI when citing the analysis.

No release or DOI has been created by preparing this folder.

Official guides:
- GitHub import: https://docs.github.com/en/migrations/importing-source-code/using-the-command-line-to-import-source-code/adding-locally-hosted-code-to-github
- GitHub/Zenodo integration: https://help.zenodo.org/docs/vcs/enable-repository/
- Zenodo metadata: https://help.zenodo.org/docs/vcs/describe-software/zenodo-json/
- Zenodo licence and rights: https://help.zenodo.org/docs/deposit/describe-records/licenses/
- Restore packages: https://rstudio.github.io/renv/reference/restore.html
