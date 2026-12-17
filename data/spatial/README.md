# Optional geographic boundary input

## Provenance

The author confirmed on 17 December 2026 that the `India_State_Boundary` shapefile used for Figure 2 was obtained from:

Tiwari A. *India State and Country Shapefile – Updated January 2020*. GitHub repository: <https://github.com/AnujTiwari/India-State-and-Country-Shapefile-Updated-Jan-2020>.

The repository describes its boundary data as representing updated Indian state/UT boundaries, including the 2019 Jammu and Kashmir reorganisation and 2020 union territory merger. Its README allows personal use but no explicit redistribution licence was identified. The original repository should be consulted for the boundary source and any permissions required. The MIT licence in this project does not apply to those files.

**The third-party boundary files and generated maps are not redistributed in this repository.** Source attribution and the SHA-256 checksums of the exact geometry and companion files used by the author are supplied here.

## Reproduce Figure 2

After obtaining the files for authorised use from the source, place the matching `India_State_Boundary.shp`, `.shx`, `.dbf`, `.prj`, `.cpg`, `.sbn` and `.sbx` files in this folder. Compare them with [boundary_checksums_sha256.txt](boundary_checksums_sha256.txt). The hashes identify the exact seven files used; if any differ, resolve the source/version discrepancy before recreating the map.

After running the main statistical pipeline, execute from the project root:

```r
source("R/12_mapping.R")
source("R/15_main_tables_figures_word_export.R")
```

Alternatively set `Sys.setenv(NFHS6_INCLUDE_MAP = "1")` before running the full pipeline in a fresh project copy. The source data can be obtained separately; all spatial computations are in Script 12. Script 15 uses the resulting map to assemble the main tables-and-figures Word document.

The author successfully generated the map with the exact supplied boundary files in the verified R environment. The default statistical workflow runs without spatial input. The repository intentionally excludes third-party geography, so Figure 2 requires the external files above. Do not substitute another administrative map without rechecking the geometry and name harmonisation.
