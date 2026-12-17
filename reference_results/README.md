# Frozen reference results

Selected CSV files were copied unchanged from the author's uploaded project, with paths relative to its `outputs/` directory preserved. These files are **not used as inputs**. They record the validated manuscript-era results (including the corrected bootstrap validation). 

`check_reference_results.R` compares newly generated outputs with these reference CSVs using a relative numerical tolerance of 1e-7 and exact row/column/label agreement. A mismatch indicates a need to investigate the software environment, random-number behaviour, PCA signs or cluster-label order; it does not automatically invalidate a mathematically equivalent solution. Do not overwrite the reference files to silence a failed check.

The author executed the cleaned pipeline and all 24 reference comparisons passed on 17 December 2026. See [the verification report](../docs/reference_comparison.csv). The MIT code licence is not a separate licence for the underlying third-party NFHS source data.
