# Package startup and shared-drive access map

## Correction implemented in development version 0.0.0.9234

The audit below records the previous behavior at commit `f4ba846`. Startup now
reads only the existing registry RDS into the registry memory cache:

```text
.onLoad → S7 registration → tarr_pop_startup_setup
  → configured_cube_path
  → tarr_series_registry → memoised registry → read_cube_registry_cache
```

Normal configured startup performs no cube directory listings, HDF5 inventories,
scalar HDF5 reads, directory creation, configuration writes, or registry writes.
It still resolves/normalizes paths and checks/reads the small registry file.
`pop_catalog` selection is unchanged. Missing/invalid registry failures are
deferred until series lookup; approved interactive recovery warns about several
minutes of VPN work, rebuilds once, and retries once. Noninteractive callers
receive an explicit rebuild command. Explicit initialization retains the old
initialization/rebuild behavior. Population arrays remain delayed.

See the [validation summary](startup-registry-validation.md) for measured
startup call counts, regression results, and dependency-version limitations.

## Original audit: behavior before the correction

Audit date: January 1, 2027. Repository: `tarr.pop` 0.0.0.9233, commit
`f4ba846`. This report treats “TerraPop” as this package. It describes this
checkout; an older installed version may behave differently.

## Principal finding

Every fresh namespace load with a configured cube folder runs `init_cubes()`.
That function unconditionally runs `rebuild_poparray_registry()`. An existing
`cache/cube_registry.rds` does **not** prevent the rebuild.

Consequently, normal startup performs two recursive directory listings, scans
the internal HDF5 structure of every discovered file, reads individual scalar
metadata datasets from every valid cube, and overwrites the registry on the
shared drive. This happens even if no cube will be used in that session.

The numeric population arrays are not extracted by this startup path. Delayed
population computation does not prevent synchronous filesystem and metadata I/O.

## Main call map

Counts below are per fresh load, assuming a configured, existing root, at least
one cube in `base/`, successful inventories, and setup not disabled.

```mermaid
flowchart TD
    A["library(tarr.pop) / loadNamespace"] --> B[".onLoad: once"]
    B --> C["S7::methods_register: once"]
    B --> D["tarr_pop_startup_setup: once"]
    D --> E["tarr_pop_skip_cube_setup: once"]
    E -->|true| STOP["Return without cube setup"]
    D --> F["configured_cube_path: once"]
    F --> G["Option, otherwise user YAML config"]
    D --> H["init_cubes: once"]
    H --> I["set_cube_path: once; create root; persist config"]
    H --> J["dir.create: seven subdirectories"]
    H --> K["copy_bundled_cubes_to_base: once"]
    K --> L["cube_files_present: recursive listing #1"]
    L -->|any HDF5 file exists| M["Return without copying"]
    L -->|none exists| N["Discover bundled HDF5 files; copy if available"]
    H --> O["rebuild_poparray_registry: once, unconditional"]
    O --> P["cube_registry_inventory: recursive listing #2"]
    P --> Q["Normalize N paths; file.info for N files"]
    O --> R["build_poparray_registry: once"]
    R --> S["h5_inventory / rhdf5::h5ls: N times"]
    R --> T["h5_has_cube_schema: N times; inspect inventory in memory"]
    R --> U["read_series_row: M times"]
    U --> V["5 to 9 optional metadata checks per valid cube"]
    V --> W["Each present scalar: h5_read_scalar_chr → rhdf5::h5read"]
    O --> X["cube_registry_cache_file: once; create cache directory"]
    O --> Y["write_cube_registry_cache: once; create cache directory again"]
    Y --> Z["saveRDS: overwrite shared registry"]
    O --> RESET["memoise::forget: clear two in-memory caches"]
```

`N` = all `.h5` / `.hdf5` files found recursively in `base/`.
`M` = files passing the cube-schema checks, with `0 <= M <= N`.
If `base/` does not exist, registry discovery falls back to the root directory.
Normally `init_cubes()` has just attempted to create `base/`.

## Function-by-function ledger

| Function | Normal calls | Work and possible shared-drive access |
|---|---:|---|
| `.onLoad()` | 1 | Registers S7 methods, then runs setup. |
| `tarr_pop_startup_setup()` | 1 | Resolves configuration and calls initialization. |
| `tarr_pop_skip_cube_setup()` | 1 | Reads environment variable only. |
| `configured_cube_path()` | 1 | Reads option first; otherwise reads user configuration. |
| `read_cube_path_config()` | 0 or 1 | `file.exists()` and, if present, `yaml::read_yaml()` on user config. |
| `init_cubes()` | 1 | Calls all initialization branches, including registry rebuild. |
| `set_cube_path()` | 1 | `dir.create(root)`, `normalizePath(root)`, sets session option, persists YAML. |
| `write_cube_path_config()` | 1 | Creates config directory, writes YAML, normalizes config pathname. |
| `copy_bundled_cubes_to_base()` | 1 | First checks all of `base/` recursively. |
| `cube_files_present()` | 1 | `list.files(recursive = TRUE)` returns the complete matching listing before testing its length. Does not stop at the first match. |
| `rebuild_poparray_registry()` | 1 | Normalizes root, discovers files, builds and writes registry, clears memoised registries. |
| `cube_registry_inventory()` | 1 | Calls `resolve_cube_base_dir()`, recursive `list.files()`, vectorized path normalization, vectorized `file.info()`. |
| `resolve_cube_base_dir()` | 1 | Checks `dir.exists(base)` and normalizes base, or root fallback. |
| `build_poparray_registry()` | 1 | Two passes: inventory/schema for N files, then row reads for M files. Binds, joins, sorts rows in memory. |
| `h5_inventory()` | N | Calls `rhdf5::h5ls()` once per file on the successful path. |
| `h5_has_cube_schema()` | N | Five in-memory inventory checks per file; no additional HDF5 scan when supplied inventory exists. |
| `read_series_row()` | M | Normalizes cube path and reads identification/discovery metadata. |
| `h5_read_scalar_chr_if_present()` | 5M to 9M | Checks inventory in memory; reads only if dataset is present. |
| `h5_read_scalar_chr()` → `rhdf5::h5read()` | 0 to 9M | One call per present scalar examined; commonly 5M when all five primary fields exist and identification fields are nonblank. |
| `cube_registry_cache_file()` | 1 | Creates cache directory and normalizes registry pathname. |
| `write_cube_registry_cache()` | 1 | Creates cache directory again and calls `saveRDS()` once. |
| `memoise::forget()` | 2 | Invalidates inventory and registry memoisation in memory. |
| `read_cube_registry_cache()` | **0** | Existing registry is not consulted during startup rebuild. |
| `.cube_registry_inventory_memoised()` | **0** | Rebuild calls the original inventory function directly. |
| `get_cube_metadata_cached()` | **0** | The cube-opening metadata cache does not protect startup. |
| `open_poparray()` | **0** | Startup does not open a population array through this API. |

The configuration path comes from `tools::R_user_dir("tarr.pop", "config")`,
with filename `cube_path.yml`. It is separate from the cube root. It may itself
be remote if the user's profile/config location is redirected to a server.
The option `tarr.pop.cube_path` avoids the config **read**, but startup still
persists the config because `init_cubes()` defaults to `persist = TRUE`.

Simple path-building helpers (`tarr_pop_cube_base_dir()`,
`tarr_pop_cube_cache_dir()`, `tarr_pop_cube_registry_cache_file()`) use
`file.path()`; building a string does not itself read a remote directory.

### Metadata read details

`read_series_row()` examines these datasets in order:

| Output | Primary path under `cube/metadata/` | Fallbacks |
|---|---|---|
| `series_id` | `series_id` | `source/note`, then `registry/series_id`, then file stem |
| `geo` | `geo` | `registry/geo` |
| `extendable_year` | `extendable_year` | `registry/extendable_year` |
| `source` | `source/source` | None |
| `population_type` | `source/population_type` | None |

Missing paths cause no `h5read()` because their absence is known from the
inventory. Present but blank identification fields can trigger fallback reads.
Each actual scalar read is a separate `rhdf5::h5read(path, dataset)` call;
the package does not share an explicitly opened HDF5 file handle across these
calls. The inventory is reused, so this is not normally one `h5ls()` per scalar.

The five schema checks look for `cube/population`, `cube/metadata/dim_order`,
`cube/metadata/dimnames`, and the `time` and `area` role datasets. Checking for
`cube/population` here checks inventory membership; it does not read its values.

### Total work for a normal populated root

- Two recursive `list.files()` calls on the shared cube tree.
- N `h5ls()` calls, M series-row readers, and at most 9M scalar `h5read()` calls.
- One vectorized `file.info()` call covering N files.
- Ten explicit `dir.create()` invocations on shared paths: root once, seven
  subdirectories, cache directory twice. These are attempts even when folders
  already exist. Recursive directory creation may perform additional internal work.
- `normalizePath()` covers N inventory file paths, M row file paths, and four
  other shared paths. One vectorized call handles the N inventory paths.
- One registry write, plus one user-configuration write.

For example, with 100 valid files and five present primary metadata fields per
file, startup issues 100 `h5ls()` calls and 500 scalar `h5read()` calls, in
addition to directory/path/stat/write work. These are R-level counts, **not**
counts of SMB packets, HDF5 low-level reads, server requests, or bytes transferred.
One call may cause many lower-level operations; OS caching can also satisfy calls.

## Conditional branches and repetition

- `TARR_POP_SKIP_CUBE_SETUP` equal to `1`, `true`, or `yes` (case insensitive)
  returns before configuration resolution and all cube setup. S7 registration
  and dependency loading still occur.
- Without configuration, noninteractive startup returns without initialization.
  Interactive startup prompts; cancellation/no path returns without initialization.
  A configured path triggers initialization in **both** interactive and
  noninteractive sessions.
- If `base/` contains no matching files, startup resolves package `extdata`
  (`system.file()`, directory existence checks, then working-directory fallback),
  lists bundled HDF5 files nonrecursively, and copies them with `overwrite = FALSE`.
  That branch can transfer entire HDF5 files and add a directory-creation call.
  Registry discovery then scans the resulting base files as usual.
- No discovered cubes: build returns an empty data frame and startup still
  writes the registry. Discovered files but none with valid schema: build errors
  before the registry write.
- If an inventory fails, `h5_has_cube_schema(info = NULL)` retries inventory.
  If that retry succeeds, `read_series_row(info = NULL)` inventories again.
  Thus a failing-first-inventory file can reach three inventory attempts; the
  normal N-call formula assumes successful first inventories.
- `.onLoad()` runs on fresh namespace loading, not every repeated `library()`
  when the namespace is already loaded. New R processes and unloading/reloading
  repeat the work. A package importing this namespace can trigger it too.
- Explicit later calls to `init_cubes()` repeat this initialization. Other paths
  calling it include `build_cube_if_missing()` and the relevant write path in
  `cube_io.R`; these are separate from startup.

## Startup versus opening a cube later

```text
open_poparray(series_id = ...)
  resolve_cube_dir()                 # path normalization/existence checks
  tarr_series_registry(root)
    .tarr_series_registry_memoised()
      .tarr_series_registry_impl()   # on cache miss
        read_cube_registry_cache()  # file.exists + readRDS, not a rebuild
  resolve_registry_filepath()       # candidate existence/path checks
  [checkout_poparray() if requested # copies entire file locally]
  get_cube_metadata_cached()        # first open reads full semantic metadata
  HDF5Array::HDF5Array()             # construct delayed population handle
  cached metadata accessors / label validation / new_poparray()
```

Opening by `filepath` bypasses registry lookup. Repeated opens can reuse
metadata and registry caches in the same R process, while path checks and
handle construction still occur. `checkout = TRUE` helps subsequent access
to that cube; it does not prevent the earlier startup registry rebuild.

Startup keeps an HDF5 inventory for each candidate in its `scans` list, then
assembles a registry data frame. Memory grows with file count and metadata
size, rather than with population-array size. Bundled-file copying is disk I/O,
not array realization.

## Why a VPN can expose this design

The source establishes many serial metadata operations. It does not establish
which operation consumes your five to six minutes. A plausible explanation is
latency accumulated across file opens, directory traversal, and metadata reads;
48 Mbit/s throughput alone does not measure those delays. Dependency loading and
the package installation itself can add remote I/O if the R library is also on
the shared drive. That is outside the cube-root call counts above.

Useful comparison in two otherwise equivalent **fresh** R sessions:

```r
# Session A: normal startup, using existing storage configuration
system.time(library(tarr.pop))

# Session B: fresh R process, same library and network connection
Sys.setenv(TARR_POP_SKIP_CUBE_SETUP = "true")
system.time(library(tarr.pop))
```

Do not compare two `library()` calls in one process: the second normally skips
namespace startup. The comparison separates cube initialization from the
remaining load approximately; filesystem cache warming can affect timings.
The existing skip flag bypasses directory creation, seeding, and automatic
registry refresh. Use it with an already initialized root and existing valid
registry; refresh explicitly after actual cube changes.

## Recommended design direction

Make normal startup register methods and resolve configuration without rebuilding
or seeding storage. Keep directory initialization and bundled-file installation
explicit in `init_cubes()`, and registry refresh explicit in
`rebuild_poparray_registry()`. Normal series lookup can use the existing persisted
registry, as its implementation already does. Avoid replacing the rebuild with
another per-file freshness scan at startup: that retains the VPN round trips.

This report changes no package behavior. Any implementation should add regression
coverage asserting zero cube directory listings, HDF5 inventories, scalar reads,
and registry writes during ordinary startup of initialized storage, while keeping
explicit initialization/rebuild tests and delayed cube-opening tests.

## Evidence and validation limits

Source entry points:

- `R/tarr.pop-package.R:48–77`: skip flag, setup, `.onLoad()`.
- `R/cube_storage.R:15–78`: configuration paths and persistence.
- `R/cube_storage.R:131–208`: path setup, recursive presence check, seeding,
  initialization, unconditional rebuild.
- `R/cube_storage.R:260–286`: base directory and cache path resolution.
- `R/open_pop_array.r:50–181`: HDF5 inventory/schema and scalar registry reads.
- `R/open_pop_array.r:185–253`: recursive registry discovery and RDS read/write.
- `R/open_pop_array.r:474–588`: cached registry lookup and explicit rebuild.
- `R/open_pop_array.r:745` onward: opening and optional checkout.

The code graph provided function definitions but returned no outbound call
edges for startup. Relationships were therefore verified from current source.
Counts are source-derived, not measured on your VPN or installed package.

R 4.6.2 is available here, but `tarr.pop`, `rhdf5`, `DelayedArray`, and
`HDF5Array` are not installed. Runtime HDF5 tracing and target-version dependency
verification could not be performed. The report does not introduce dependency
API usage or claim measured low-level HDF5 behavior.

No executable package code changed. Automated tests run: 0; passing/failing/
skipped: 0/0/0. Existing relevant tests were inspected in
`tests/testthat/test-cube-storage.R` and discovery/opening coverage located in
`tests/testthat/test-open_pop_array.R`. Full-suite and R CMD check validation
were deferred because this is a source audit, not an implementation change.
