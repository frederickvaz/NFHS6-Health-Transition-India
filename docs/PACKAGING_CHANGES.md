# Packaging audit

Prepared from the author-uploaded GitHub_NFHS6_Health_Transition_R_Project.zip. The saved corrected validation output reports mean Jaccard 0.813 and five of six criteria met, consistent with the final manuscript.

Changes made to the distribution copy only:
- Replaced outdated README, setup preflight, initial/full pipeline wrappers and Script 99; added an explicit dependency list, environment capture and reference-check wrapper.
- Removed obsolete Script 14C (superseded by 14G).
- Updated the **reporting-only** Script 14D audit to reference the final supplementary appendix and the later tables/figures; S3 expects 30 rows (wide presentation), and S4 expects five rows for k=2–6. S1–S5 row checks are exact, not merely minimum rows.
- Copied all other retained original R scripts, the workbook and dictionary byte-for-byte. No analytical settings or results changed. The saved 09, 14H and 14G are the corrected versions.
- Removed RStudio session caches, processed RDS, generated duplicate outputs, and old template decision/correction logs (empty templates with obsolete filenames).
- Preserved selected frozen result CSVs as independent reference targets.
- Withheld third-party boundaries and derived maps pending documented rights; preserved exact input hashes. The workbook and dictionary were initially privately bundled for author review, followed by author confirmation that the curated workbook may be redistributed.
- At the initial packaging stage, the new master workflow was statically reviewed. The author subsequently executed it on the local R installation and generated a genuine renv.lock. The historical session record is not the final analysis environment.

The author subsequently completed the clean local run and approved the original code licence, confirmed the boundary provenance and confirmed the curated workbook may be redistributed. Citation/creator review and deposition remain release gates.

Note: Original comments in Script 08 about parallel analysis and Script 09 about the ecological-unit count reflect earlier development. The executable settings and final reporting, not those comments, establish the primary three-PC solution and 35 units. Script 09 explicitly uses 1000 bootstrap iterations, independently of the old 500-replication constant in 00_config.R.


## Final deposition copy (17 December 2026)

- Preserved all 26 R pipeline scripts, five root-level R utility/runner scripts, the original RStudio project, raw analytical workbook, dictionary, 24 reference CSVs and the author's genuine renv.lock byte-for-byte.
- Copied the author's successful reference-comparison CSV to docs, and verified 24/24 regenerated output CSVs against the frozen reference CSVs independently from the uploaded files.
- Updated README, source attribution, release checklist, software metadata and licence; removed the obsolete draft licence and placed the approved standard MIT text at the root.
- Removed 202 gitignored files from the deposition copy only; no original local project files were deleted.
- The author confirmed the shapefile source, code licence and curated workbook redistribution permission. Third-party boundary data and generated artifacts remain excluded. Authors and actual publication metadata must be verified when depositing.
- No R analysis was rerun during this final repackaging and no DOI was created.
