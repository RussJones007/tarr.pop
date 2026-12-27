# Agecraft API review and development build — 2026-12-27

## Changes in tarr.pop 0.0.0.9233

Replaced the removed `agecraft::age_intervals()` call with
`agecraft::interval_definitions()` in `pa_normalize_age_intervals()`. This
restores interval-vector and scheme inputs to `group_ages()`, `collapse_dim()`
and population views. DESCRIPTION requires agecraft >= 0.1.0.9020 and pins
revision `12a8085000528aa1dffa838223ae4ac194b9faec`, available on origin/main
of the agecraft repository. README documents the current constructors and
scheme discovery; NEWS summarizes this development version separately from
0.0.0.9232. Two archived examples now use the supported interval coercion.

Added coverage for open-ended bounds, year units and rejection of day schemes.
Updated diagnostic assertions for reversed intervals and ambiguous mappings.
Overlap tests now verify that a unique direct published aggregate is selected
without summing its detailed subgroups. The no-extraction test checks the
metadata-only mapping plan, while separate value checks cover aggregation.

All nine distinct qualified agecraft symbols in R, data-raw and QMD sources
are exported by the reviewed agecraft revision. Remaining calls use supported
arguments; no age-calculation/date argument migrations apply. Historical
migration notes describe earlier revisions and remain historical records.

The runtime change reads interval metadata only and adds no population-array
realization. Existing lazy HDF5 aggregation, dimension metadata, public
signatures and saved-view formats are preserved. Cubes require no rebuild.
No public roxygen contract changed, so documentation regeneration was unnecessary.

## Validation

Validation used R 4.6.2, agecraft 0.1.0.9020 from the pinned source revision,
DelayedArray 0.36.0 and HDF5Array 1.38.0. Agecraft was installed into
`/tmp/tarr-pop-agecraft-api-library`; the default installed agecraft 0.1.0.9018
was not replaced. Child build/check processes disabled the user startup profile
to preserve the intended dependency-library ordering.

The full source suite plus the corrected overlap-file rerun produced 2,389
passing assertions across 39 files, with zero failures, errors, skips or test
warnings. This includes source-only Census, SEER and TDC ingestion tests.
The fresh installed-package suite in R CMD check passed 2,130 assertions, with
zero failures or test warnings and 29 expected skips: source-only ingestion
scripts are excluded from the built package. Examples passed. Vignettes built
successfully during source-package preparation. Production ingestion jobs
were not run and population cubes were not modified.

Commands used (with the temporary dependency library prepended):

```r
res <- devtools::test(reporter = "summary")
res <- devtools::test(filter = "^current-overlap$", reporter = "summary")
pkgbuild::build(path = ".", vignettes = TRUE, manual = FALSE)
```

```sh
R CMD check --output=/tmp/tarr-pop-9233-verified-check \
  /tmp/tarr-pop-9233-verified-build/tarr.pop_0.0.0.9233.tar.gz
```

The full check includes tests, examples, vignette rebuilding and PDF manual
checks; neither tests nor vignettes nor manual checks were disabled.

Logs:

- `/tmp/tarr-pop-9233-full-tests.log`
- `/tmp/tarr-pop-9233-overlap-retest.log`
- `/tmp/tarr-pop-9233-verified-build.log`
- `/tmp/tarr-pop-9233-verified-check/tarr.pop.Rcheck/00check.log`

## Full check status

R CMD check completed with **0 errors, 8 warnings and 4 notes**. Vignette
rebuilding passed. This is not a clean package check.

Warnings concern nonportable filenames and vignette asset paths; duplicate
method tables for transform/scale during installation; non-ASCII projection
code; dependency usage including unexported cli/DelayedArray functions; S3
as.data.frame signature consistency; missing documentation; Rd usage; and PDF
manual generation because the system lacks `inconsolata.sty`. The manual
fallback without an index passed. Notes concern the included `.codex` directory,
DESCRIPTION formatting, undefined globals and undeclared vignette dependencies.
These diagnostics were recorded rather than expanding this compatibility
update into unrelated package cleanup. `git diff --check` passed.

Source and Linux binary archives are rebuilt from the committed package into
`/home/russ/R/Projects/`, named for version 0.0.0.9233. No production cubes or
installed default package libraries are changed by the rebuild.
