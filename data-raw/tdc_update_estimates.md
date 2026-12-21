# Update the TDC county estimates with the 2025 vintage

Run from the tarr.pop repository root, using the dependencies required by its
DESCRIPTION (including agecraft >= 0.1.0.9021):

```r
devtools::load_all()
source("data-raw/tdc_update_estimates.r")
result <- update_tdc_estimates(
  source_file = "/home/russ/R/Projects/Population/Estimates/Texas Demographic Center/asre/2025_ASRE_Estimate_alldata.csv",
  cube_root = "/home/russ/R/Projects/Population/Cubes"
)
```

Sourcing the script only defines functions. Calling `update_tdc_estimates()`
validates the CSV, builds and checks a candidate, copies and verifies a backup,
and replaces `base/tdc_estimates_county.h5`. Close other sessions that could write
to this cube before running it. The registry is refreshed after installation.

The source's `Year` codes are dates: `202004` is the April 2020 census;
`202107` through `202507` are July estimates. Only the latter are ingested.
There are no January 2026 estimates in this CSV. All 254 counties are included;
Texas statewide rows and demographic totals are used for validation only.
Race and ethnicity retain the existing combined, mutually exclusive categories.

The result preserves 2011-2020 exactly, replaces 2021-2024, and adds 2025.
It retains dimensions, roles, age applicability, cube identity and metadata
history, and records the vintage, replacement years and exclusions in source metadata.
The historical `85 +` coordinate remains present but is structural NA for the
incoming years, whose valid age partition is `< 1`, 1-94, and `95 +`.

CSV parsing and the incoming table/array are **eager**; the incoming double
array occupies about 10 MB, with additional
memory for parsing and reshaping. The old cube remains HDF5-backed and is copied
in blocks. Exhaustive numeric validation realizes one year at a time, about
1-2 MB per array. No whole-cube data frame is created.

The backup is a full numeric copy under `backups/`, with a timestamped name.
A matching validation CSV records each year's population and changed-cell count.
Metadata history alone is not a numeric backup. Candidate validation failures
leave the installed cube unchanged. Installation uses a rename over the original;
it fails safely if that operation is unsupported. A registry failure after
installation leaves the new cube and backup intact; rerun
`tarr.pop::rebuild_poparray_registry(cube_root)` in that case.

Tests are in `tests/testthat/test-tdc-vintage-update.R`. They cover date codes,
county-only filtering, category mapping, incomplete and invalid data, duplicate
keys, structural NAs, label alignment and delayed-array compatibility. The update
itself also compares every retained historical cell and every incoming cell
before installation. No package exports or public documentation change.

## Completed update

The update was installed on December 21, 2026. Coverage is now 2011-2025 for
254 counties. Exhaustive candidate comparisons confirmed unchanged values for
2011-2020 and exact incoming-array agreement for 2021-2025, including structural
NAs. The 2025 county population sum is 31,712,456.

| Year | Changed cells versus prior cube | Population |
| --- | ---: | ---: |
| 2021 | 96,163 | 29,572,674 |
| 2022 | 108,132 | 30,118,002 |
| 2023 | 116,862 | 30,719,239 |
| 2024 | 122,269 | 31,318,575 |
| 2025 | New year | 31,712,456 |

Numeric backup:
`/home/russ/R/Projects/Population/Cubes/backups/tdc_estimates_county-before-2025-vintage-20261221-055717.h5`

Validation report: same path with `.h5` replaced by `-validation.csv`.

Validation selected the existing ingestion, metadata-history and TDC tests
because this workflow reuses their blockwise writer and metadata contracts.
Those existing tests passed 213 assertions; the final script-specific tests
passed 21 assertions (234 total, zero failed, zero skipped). Full-suite testing
and R CMD check were deferred: no package implementation, version or exports
changed. The real-data update additionally validated every cell before installing.

The session used the repository's tarr.pop via `devtools::load_all()` and a local
agecraft 0.1.0.9025 binary installed into `/tmp/tdc-update-library`, prepended to
`.libPaths()` for this session only. Global libraries were unchanged.
Installed HDF5Array is 1.38.0; DelayedArray is 0.36.0 (the target 0.36.3 was not
available). The used delayed-array constructor, coercion, block extraction and
HDF5 round trips were verified in this environment; exact 0.36.3 validation was
not performed. Existing namespace-load warnings were emitted during testing.
