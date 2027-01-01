# tarr.pop 0.0.0.9234 (development version)

* Preload the existing lightweight registry at startup without scanning HDF5
  cubes, seeding storage, creating cube directories, or rebuilding the registry.
  Keep `pop_catalog` series selection and in-memory registry reuse unchanged.
* Defer missing or invalid registry errors until series lookup. Interactive
  lookup failures offer a rebuild only after warning that it may take several
  minutes over a VPN; explicit approval permits one rebuild and one retry.
  Scripts receive an actionable error without prompting or rebuilding.
* Keep initialization and registry refresh available explicitly through
  `init_cubes()` and `rebuild_poparray_registry()`. Selected-cube metadata errors
  remain separate from registry recovery. Population data remain delayed.

# tarr.pop 0.0.0.9233 (development version)

* Restore interval-vector and age-scheme grouping after the agecraft API refactor
  by replacing the removed `age_intervals()` accessor with `interval_definitions()`.
  This also fixes age definitions used by `collapse_dim()` and population views.
* Require agecraft >= 0.1.0.9020 and pin verified revision `12a8085`. Update
  installation guidance and archived coercion examples to the current API.
* Add regression coverage for interval bounds, open-ended groups, year units,
  and rejection of day-based schemes; refresh diagnostic assertions and verify
  direct published matches without summing overlapping subgroups.
* Full validation: source tests and installed-package tests pass; examples and
  vignette rebuilding pass. R CMD check reports no errors, 8 warnings and 4 notes;
  details and environment limitations are recorded in the API review note.
* Preserve lazy HDF5 processing, dimension metadata and saved-view formats.
  Existing population cubes do not require rebuilding.

# tarr.pop 0.0.0.9232 (development version)

## Agecraft interval integration

- `group_ages()` accepts `by` (numeric cuts, character intervals, Agecraft intervals or schemes), with `age_groups` retained as an alias.
- `collapse_dim()` accepts interval definitions on age-semantic dimensions. Agecraft supplies parsing and exact mapping via `map_age_intervals()`, once per applicable source schema. Partial population coverage is no longer mislabeled as an exact aggregate.
- Population views store canonical interval snapshots; fixed-width construction remains in Agecraft.
- Require Agecraft >= 0.1.0.9010 and pin the verified GitHub revision. Prefer a single direct aggregate when mappings are ambiguous; otherwise reject ambiguity, including duplicate direct matches. Unique mappings exclude unused overlapping candidates.

# tarr.pop 0.0.0.9231 (development version)

Changes since development version 0.0.0.9230.

* Migrated age grouping, interval safety checks, and data-frame age ordering to
  the refactored agecraft interval API. Requires agecraft >= 0.1.0.9021 and
  uses the canonical `age_interval_presets` data.
* Updated maintained Census, TDC, and SEER ingestion scripts, examples,
  package help, and contributor guidance for the new interval API.
* Clarified accepted age-grouping inputs: character interval labels, numeric
  breaks, and `age_interval` vectors are supported; categorical `age_group`
  assignments are explicitly rejected.
* Preserved HDF5-backed processing, population values, dimension roles,
  semantic metadata, and saved-view label contracts. Existing population
  cubes do not require rebuilding for the API migration.
* Expanded regression coverage for interval inputs, age ordering, overlap
  safeguards, and categorical assignment rejection. Recorded dependency,
  serialized-metadata, and compatibility audits in the migration report,
  including a separate existing grouping limitation for open-ended intervals
  without applicability metadata.


# tarr.pop 0.0.0.9229 (development version)

Changes since development version 0.0.0.9228.

- Added a reproducible February 2026 SEER rebuild script for the 1990-2024 Texas county estimates.
  It streams annual buffers, reconciles single and grouped ages, excludes the Texas aggregate, and writes current-schema cubes with validated partitions, fixed-schema applicability, and revision history.
  The grouped cube now supports 20 age groups ending in 85-89 and 90+.

- Renamed the public `project()` input argument from `parray` to `x` for consistency with other array functions.
  Named calls should use `x =`; positional calls are unchanged.

- Introduced virtual S4 `demographic_array`, extending DelayedArray, as the shared superclass of sibling classes `poparray` and `poparray_projection`.
  Shared slots and structural validation cover dimension roles, current semantics, applicability, source provenance, and the value-column name.

- Added subclass reconstruction and shared lazy subsetting, filtering, positional slicing, renaming, and relocation.
  Projection transformations preserve forecasting metadata; count arrays retain analysis grouping.
  Canonical role/source/metadata accessors now support both subclasses and preserve projection-specific provenance during edits.

- Projection dimension selection supports retaining, reordering, and renaming all axes, but rejects omissions requiring uncertainty aggregation.
  Combined projection objects reject scalar reductions until a statistic is explicitly extracted.
  Dropping standard-error statistics never creates a count array.

- Fixed projection validation after statistic filtering: declarations follow retained labels while the statistical axis remains non-additive.
  Updated class documentation and added inheritance, dispatch, laziness, and numerical boundary regression coverage.
  Corrected stale projection examples and declared the withr test dependency.
  Existing HDF5 schemas remain unchanged.

# tarr.pop 0.0.0.9228

Changes since development version 0.0.0.9227.

- Filtering and subsetting now remove absent labels from `overlap_levels`.
  When all declared overlaps are removed and the retained labels pass the existing overlap guard, the returned dimension is marked as a partition.
  Unknown relationships and remaining interval overlaps retain their guards; source cube metadata on disk is unchanged.

- Updated `POPARRAY_CLASS.md` to describe current semantic updates, applicability, guarded selection and aggregation, blockwise statistics, persistence, and experimental saved view recipes.
  Clarified that transformed objects can have different semantics while source cube metadata is preserved.

- Standardized headers across all 36 R scripts, describing architectural decisions, public interfaces, and helpers.
  Preserved authorship and existing creation dates, identified dates inferred from Git, and removed revision histories without changing executable code or roxygen documentation.

- Clarified `select.poparray()` documentation and registered its S3 method in the namespace.

- Declared missing direct dependencies on IRanges, S4Arrays, graphics, grDevices, tools, and utils in `DESCRIPTION`.

- Removed generated vignette caches and local build artifacts, and expanded vignette artifact exclusions in `.Rbuildignore`.

# tarr.pop 0.0.0.9227

Changes since development version 0.0.0.9226.

- Added an experimental S7 `poparray_view` recipe with plain-data RDS persistence, fixed operation replay, minimal source compatibility checks, and source checkout support.
  Views record transformations without saving population values.
  Added `view_group_ages()`, default named storage, a separate view registry and `list_poparray_views()`, descriptive metadata editing, and printing without replay.
  `init_cubes()` creates a sibling `views` directory.

- Added regression coverage for semantic metadata preservation, guarded aggregation, bounded reads, cross-session restoration, and independent temporary HDF5 lifetimes after garbage collection.
  Source validation remains strict: appending years currently invalidates existing view definitions.

# tarr.pop 0.0.0.9226

Changes since development version 0.0.0.9225.

- Added `select()` for poparray dimensions with tidyselect name helpers, ordering, and renaming.
  Omitted dimensions are collapsed in original array order and dropped, while omitted time/area roles remain singleton dimensions.
  Predicate selectors are unsupported; existing overlap and applicability guards remain active.
  Reordering and renaming stay lazy, and reductions use bounded HDF5-backed computation.

- Fixed subsetting so conversion of a subsetted poparray to DelayedArray preserves dimension names and labels on the underlying delayed object.

- Expanded and refined the introduction with explanations of population cubes, array and HDF5 storage, metadata manipulation, and the TDC source.

## Linked-measure branch summary

- Added aligned population estimate and ACS margin-of-error bundles, measure selection, shared HDF5 persistence, and coordinated count/MOE reductions. Alignment, uncertainty compatibility, missingness, and aggregation guards protect these operations; usage notes and regression tests cover the APIs.
- Migrated age interval conversion, grouping, ordering, and overlap checks from rage to agecraft throughout package code, source scripts, and examples.
- Preserved dimension names during delayed subsetting and improved introductory documentation. The select.poparray() design remains future work.

# tarr.pop 0.0.0.9225 (development version)

Changes since development version 0.0.0.9224.

## Dependency migration

- Replaced rage with agecraft for age interval conversion, ordering, age grouping, and overlap checks. Updated data preparation scripts and vignettes to use agecraft, and age-group examples to use agecraft::age_group_presets.
- Added regression tests for preset-based grouping, population totals, delayed HDF5-backed results, metadata preservation, and infant/open-ended interval safety. Existing age filtering, applicability, collapse, and Census vintage tests also pass with agecraft.

## Linked population estimates and margins of error

- Added poparray_measures(), select_measures(), save_measures(), and open_measures() for aligned population estimates and companion ACS margins of error, with shared coordinates and semantics in HDF5 storage.
- Added coordinated collapse_dim() reductions: population counts are summed and compatible ACS margins of error use sqrt(sum(moe\^2)), with derived uncertainty metadata recording the covariance limitation. Missing estimates, missing MOEs, and negative MOE sentinels propagate to paired results.
- Enforced alignment and compatibility contracts, blocked reductions across reference periods and unsupported statistics, and retained explicit handling of legacy single-measure cubes. Added usage documentation and tests for storage round trips, selection, safety checks, and fractional MOE results.

# tarr.pop 0.0.0.9224 (development version)

Changes since development version 0.0.0.9223.

## Example cube and documentation

- Regenerated the bundled TDC example for Collin, Dallas, Denton, and Tarrant counties in 2015–2018. Named subsetting preserves dimension semantics; older source cubes receive documented age and race/ethnicity applicability rules when those metadata are absent. Saving and reopening verifies that dimension labels and semantics survive the HDF5 round trip.
- Expanded the introduction's explanation of array storage, delayed computation, and dimension-label helpers. Removed manual applicability assignment because the bundled example now includes the reporting-period metadata.
- Added an open_poparray() internals vignette with call-sequence diagrams, support-function explanations, cache and validation limits, and executable direct-file, registry, checkout, and cold/warm trace examples. Linked the walkthrough from the function help and API reference.
- Clarified the package description's population coverage and delayed workflow.

## Maintenance

- Normalized checkout paths in open_poparray() tests for consistent comparisons on Windows and Linux, refreshed generic imports and method registrations, and removed obsolete commented utility code.
- Corrected the example script's object-size reference and used an explicit filepath argument when reopening the saved cube.

# tarr.pop 0.0.0.9223 (development version)

Changes since development version 0.0.0.9222.

## New features

- Added metadata-only `group_by()` and `ungroup()` for cube dimensions, with grouping preserved through lazy axis operations and inspected by `group_vars()` and `groups()`.
- Added `summarise()` / `summarize()` for one named population sum, including `.by`, output grouping controls, and `na.rm`. Required roles and applicability controllers must remain grouped. Overlap is checked before population reads; reductions use bounded blocks and temporary HDF5 storage with double sums. Structurally unavailable groups remain `NA`, even with `na.rm = TRUE`.
- Added lazy `slice_head()` and `slice_tail()` for first or last coordinates in an explicitly named dimension, supporting dplyr's `n` and `prop` size rules.
- Added lazy `rename_with()` for transforming selected dimension names while updating roles, semantic names, and applicability controller references.
- Added lazy `slice()` for integer positions in an explicitly named dimension. Dimensions and roles are retained, applicability is trimmed, duplicate retained positions are rejected, and time order is preserved.
- Added lazy `relocate()` for dimension order with tidy-select selectors and `.before`/`.after`. It preserves named semantics and roles without rewriting or rechunking the backing HDF5 dataset.

## Documentation and design notes

- Added a long-form `open_poparray()` implementation vignette with call-sequence diagrams, support-function explanations, cache and validation limits, and executable direct-file, registry, checkout, and cold/warm trace examples.
- Reorganized the API reference into purpose-based categories covering all exported functions and supported generic methods. Examples use the bundled population cube and explain metadata-only operations, lazy views, bounded computation, and EAGER conversions.
- Documented grouping as an in-memory analysis setting, supported summary expressions, required role/controller retention, and applicable missingness versus structural exclusions.
- Added proposals for ACS/SVI numeric-measure metadata, geographic hierarchy and grouping metadata, package separation and TexasPop, and shared storage for ACS measures. These notes describe future designs, not implemented APIs.

## Testing and fixes

- Replaced the utility test's local census-series dependency with the bundled example cube and exact label/removal expectations.
- Added regression coverage for lazy dimension verbs, grouping preservation, overlap preflight, applicability, missing values, empty dimensions, double sums beyond the integer limit, and HDF5 round trips.
- The full test suite passed 1,829 assertions with no failures or errors. Public help examples and API-reference chunks executed successfully, and the reference rendered to HTML.

# tarr.pop 0.0.0.9222

Changes since development version 0.0.0.9221.

## New features

- Cube schema 1.2.0 adds stable cube IDs and metadata revision history inside HDF5 files. Metadata setters record snapshots automatically; explicit updates accept a reason. Added history, version, snapshot, restoration, and interrupted metadata replacement recovery utilities. Rebuilds and appends preserve history and record time coverage without retaining earlier population datasets.
- Label helpers now resolve demographic dimensions by semantic domain and area/time dimensions by role, with conventional names as demographic fallbacks. Added `times()` with `years()` retained as an alias. Label helpers and `dim_labels()` accept `missing = "null"` for absent dimensions; errors remain the default, and ambiguous domains require explicit selection.
- `age_overlaps()` returns a logical index selecting whole age categories overlapping inclusive age bounds. It inspects labels only and supports ordinary lazy dimension indexing, including negated selections.
- `rename()` now renames poparray dimensions lazily using dplyr syntax. Roles, semantic names, and applicability references follow the rename; age range filtering retains its interval meaning after an age dimension is renamed.
- `filter()` now supports unary `!` and text predicates `str_detect()`, `startsWith()`, and `endsWith()` on dimension labels, including qualified calls and caller-supplied patterns. Negated age ranges complement whole category selections. Filtering stays lazy and preserves the restriction to one dimension per expression; scalar `&&`/`||` remain unsupported.
- Added blockwise `mean()`, `var()`, `min()`, `max()`, and `range()` methods for population cell counts. Structurally inapplicable cells are excluded; applicable missing values follow `na.rm`. Mean and variance guard overlap risk, while extrema allow overlapping categories. `range(finite = TRUE)` excludes non-finite values. Trimmed means and covariance are not supported.
- Standard deviation now shares a stable centered variance accumulator with `var()`, excludes structurally inapplicable cells, and guards overlap risk.
- `open_poparray(filepath = ...)` opens an HDF5 cube directly without consulting the series registry or requiring a configured cube folder. Supply exactly one of `series_id` and `filepath`; direct file opening also supports checkout copies and preserves cube metadata and delayed storage.

## Example data and documentation

- Added the small `inst/extdata/tdc_example.h5` cube containing TDC county estimates for 2015–2018, including the 2016–2017 age and race/ethnicity category changes. It can be located with `system.file()` and opened directly. Added a source script for preparing the example cube.
- Removed the older full population cubes from the installed package to reduce package size. Full cubes are built with the source scripts and stored in an external cube folder; installing the package supplies the small example.
- Rewrote the Introduction vignette as a beginner workflow using Dallas and Tarrant for all four bundled years. Examples execute and display actual tables and a plot. The guide explains applicability metadata, safe county totals, common age groups, and combining Asian and Other categories across the 2017 transition without inventing counts or discarding missing values.
- Expanded the package description and added design notes covering array verbs, semantic domains, cube metadata versioning, and source-script readability.

## Maintenance and validation

- Refactored Census build and vintage-update scripts and TDC age-support handling into smaller helpers and mapping pipelines while retaining source ordering and reporting categories. Added regression coverage for download cleanup, reader ordering, and separate ACS measure metadata.
- Made the `dim_labels()` help example self-contained with a temporary cube, removed a failing `drop_array_level()` example, and guarded TDC support tests when source-only helpers are absent from a built package.
- Added regression tests for metadata history and recovery, semantic label helpers, age overlap indexing, lazy renaming, negated and text filtering, applicability-aware statistics, and direct file opening and checkout. Removed tests that depended on the retired bundled full cubes.

# tarr.pop 0.0.0.9221

Changes since development version 0.0.0.9220.

## New features

- `overlaps()` reports declared overlap levels, declared levels still present, and current overlap risk for every dimension without reading population values. Risk uses the same interval and applicability checks as reductions; it can include uncertain overlap rather than positively established overlap.
- `drop_overlap_levels()` removes declared overlap-causing levels from selected dimensions using lazy subsetting. It preserves roles and semantic metadata, rejects removals that would empty a dimension, and leaves reduction guards active. Removing declared levels does not guarantee all overlap is resolved.
- `collapse_all()` accepts multiple dimension names or whole-number indices and collapses them sequentially. Selectors are validated before reduction, and numeric selectors refer to the original dimension order.
- `collapse_dim()` and `collapse_all()` now accept `drop = FALSE`. With `drop = TRUE`, singleton output dimensions selected for collapse are removed while other singleton dimensions remain. Required time/area dimensions and applicability controllers cannot be dropped. Results remain HDF5-backed `poparray` objects.

## Census cube construction and updates

- Added source scripts and an orchestration script for building decennial county, annual county estimate, and ACS five-year ZCTA population cubes through the package ingestion workflow. County cubes exclude state totals and demographic totals and retain separate race and ethnicity dimensions.
- Decennial readers support the processed Parquet cache or Census API inputs, including differences in label formats. Derived Hispanic counts reject incomplete source pairs and negative results.
- Annual estimate builds combine final 2010-2019 intercensal July estimates with July estimates from 2020 through the configured vintage. Independent source support checks reject missing expected demographic combinations; overlapping race alone-or-in-combination categories are recorded explicitly.
- ACS ZCTA builds discover consecutive published ACS5 end years and store population estimates and 90% margins of error in separate cubes with aligned keys. Unreported codes and negative source sentinels remain `NA`, not zero. Notes describe overlapping ACS periods, geographic limitations, and the non-additivity of margins of error.
- Added a documented Census vintage replacement workflow in `data-raw/`. It retains 2010-2019 history, replaces all July estimates from 2020 through the incoming vintage, aligns categories by labels, and writes a separate validated candidate using blockwise HDF5 copying. A separate installation step supports backup and rollback.

## Fixes and usability improvements

- Restored the packaged `population` lookup list.
- Collapse and sum overlap errors now recommend `overlaps()`, explicit removal of declared overlap levels, or filtering before retrying. Grouping errors explain how to repair source-label mappings or use `keep_unmapped` options.
- Consecutive applicability schemas with identical category sets are compressed into ranges in Census builds and vintage updates, preserving coverage, category transitions, and explicit or open endpoints.

## Documentation and validation

- Clarified that `DimSemantics` validation denotes canonical-source or reviewed dimension definitions, independently of value accuracy, completeness, and aggregation safety. Documented preservation during TDC annual updates and HDF5 persistence, plus limitations of locally selected ACS ZCTA coverage.
- Expanded Census build/update guides, collapse and overlap help, and the cube creation vignette. Archived superseded population-processing scripts.
- Added regression coverage for Census transformations and vintage replacement, overlap inspection/removal, applicability compression and persistence, multi-dimension collapse, and optional dimension dropping.
