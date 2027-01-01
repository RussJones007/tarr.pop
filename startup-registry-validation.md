# Startup registry change: development version 0.0.0.9234

January 1, 2027.

## Completed behavior

Startup reads the existing `cache/cube_registry.rds` into the memoised registry
cache. It performs no cube discovery, HDF5 inventory/metadata reads, bundled-cube
copying, cube-directory creation, configuration rewrite for an already configured
root, or registry rebuild/write. The existing `pop_catalog` list and
`open_poparray(pop_catalog$texas.demographic.center$estimates)` workflow remain
supported. Population arrays stay HDF5-backed and delayed.

Missing, corrupt, invalid, or unavailable registry failures do not prevent
startup. When opening by series ID, a registry lookup failure reports its cause
and warns that rebuilding may take several minutes over a VPN. Interactive
users must explicitly approve before rebuilding; approval permits one rebuild
and one lookup retry. Declining and noninteractive use produce an actionable
error. Errors reading the selected cube after path resolution retain their
original error and do not initiate registry recovery.

Storage initialization and registry rebuilding remain explicit public operations.
Choosing a previously unconfigured path interactively saves the path but does not
initialize storage. `TARR_POP_SKIP_CUBE_SETUP=true` retains its compatibility
meaning, now skipping the preload.

## Tests and direct observation

The targeted tests are `test-cube-storage.R`, `test-open_pop_array.R`, and the new
`test-startup-registry.R`, covering startup, registry reuse/recovery, explicit
initialization, catalog-based opening, and delayed HDF5 behavior. Initial focused
run: 127 passing checks, 0 failures, 0 test warnings, 0 skips. Final focused
coverage inside the complete suite: 133 passing checks in 36 test blocks.

Complete source suite (`devtools::test(stop_on_failure = TRUE)`): **2,425 passing
checks in 341 test blocks, 0 failures, 0 test warnings, 0 skips**; 325.8 seconds.
No affected executable behavior was excluded from the full source suite.

Installed-package suite inside `R CMD check`: **2,166 passing checks, 0 failures,
0 test warnings, 29 skipped tests**; 292.9 seconds. Skips cover source-only
Census (12), SEER (4), and TDC (13) ingestion/build/update tests because their
scripts are excluded from built packages. Those tests passed in the source run.
Startup, registry recovery, catalog selection, and lazy cube opening were not
skipped.

A separate fresh R process loaded the built candidate package while tracing
`readRDS()`, `list.files()`, `dir.create()`, `rhdf5::h5ls()`, and `rhdf5::h5read()`.
For a temporary initialized root it observed **one registry RDS read, zero cube
directory listings, zero cube directory writes, zero HDF5 inventories, and zero
HDF5 reads**. Removing the temporary RDS after startup did not prevent subsequent
registry selection, proving that the memory cache was used.

An interactive R terminal also verified the real confirmation helper: `yes`
returns TRUE; an empty answer and `maybe` each return FALSE. No actual rebuild
was performed by these terminal-input checks.

These are local regression measurements, not VPN timing or low-level SMB request
counts. Startup still needs path resolution and access to the registry file;
an unavailable share may incur filesystem timeouts.

## Build and environment

R 4.6.2; packages from the existing local 4.5 library: HDF5Array 1.38.0,
DelayedArray 0.36.0, rhdf5 2.54.0, agecraft 0.1.0.9023. DelayedArray 0.36.3 is
unavailable here, so exact-target verification remains a limitation. No new
DelayedArray/HDF5Array API calls were introduced.

Package loading emits 11 existing Bioconductor import/method-table warnings
about `transform` and `scale`; these were also reproduced with the previously
installed tarr.pop 0.0.0.9233. They occur outside testthat's test warnings.

Documentation was regenerated with `devtools::document()` (roxygen2 8.1.2).
Unrelated formatting changes in NAMESPACE and other help topics were discarded.
Existing documentation warnings concern unnamed/manual help topics.

`R CMD build` succeeded with vignette rebuilding. The initial attempt failed
because Quarto could not open its cache database in the sandbox. Repeating with
`XDG_CACHE_HOME=/tmp/tarr-pop-9234-cache` and
`DENO_DIR=/tmp/tarr-pop-9234-deno` succeeded. Build warnings concern existing
vignette asset paths longer than the portable tar limit.

Full `R CMD check` completed with **0 errors, 8 warnings, and 4 notes**.
Examples, installed-package tests, installed vignettes, and vignette output
rebuilding passed. The indexed PDF manual failed because the environment lacks
`inconsolata.sty`; the fallback manual without an index passed.

Remaining warning categories: portable filenames/long vignette asset paths;
installation-time dependency import warnings; non-ASCII code in existing files;
existing missing/unexported dependency calls and a private dependency call;
the existing `as.data.frame.poparray` generic signature; undocumented existing
S4 methods; existing Rd usage/documentation issues; and the missing LaTeX font.
Notes concern hidden development files, DESCRIPTION metadata, existing code
analysis findings, and undeclared dependencies in older vignettes. These are
outside the startup correction. This is comprehensive validation with remaining
warnings, not a clean package check.

The reproducible environment prefix for testing/building was
`R_LIBS_USER=/home/russ/R/x86_64-pc-linux-gnu-library/4.5
TARR_POP_SKIP_CUBE_SETUP=true`. Quarto used the temporary cache paths above.
Validation used `devtools::test()`, `devtools::document()`, `R CMD build`, and
`R CMD check` without disabling examples, vignettes, tests, or manual checks.

The validated source archive and logs are retained in
`/home/russ/Documents/ChatGPT/tarr-pop R package/build-0.0.0.9234/`.

The audit and this development validation note are excluded from source-package
contents through `.Rbuildignore`.
