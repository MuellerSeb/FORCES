# Developing FORCES <!--! {#forces_development} -->

FORCES provides reusable Fortran modules for environmental applications, with C
backends for operating system operations and NetCDF interoperability. Development
centres on small public APIs, explicit data ownership, and portable builds. This
guide explains where to extend the library and how to check a change. The root
[repository instructions](../AGENTS.md) define the coding and workflow rules;
the [user guide](user-guide.md) covers installation and build options, and the
[documentation guide](documentation-guide.md) covers HTML/PDF generation and publishing.

<!--! \tableofcontents -->

## Find the relevant modules

The library builds as the `forces` CMake target. Applications link against that
target; `FORCES_EXE` optionally builds a selected program as `main`.

| Location | Purpose |
| --- | --- |
| `src/mo_*.f90`, `src/mo_*.F90` | Fortran modules, with uppercase `.F90` enabling compiler preprocessing. |
| `src/*.fypp`, `src/common.fypp` | Authoritative templates and shared kind/rank definitions for generated modules. |
| `src/*_c.c`, `src/mo_os_backend.c` | C interoperability and platform backends. |
| `include/logging.h` | Application logging macros used with `mo_logging`. |
| `tests/`, `tests/files/` | Fortran test suites and input fixtures. |
| `examples/` | Standalone programs combining the library's APIs. |
| `doc/` | Doxygen pages, topics, directory descriptions, theme, and HTML/PDF build support. |

Topics organize the modules by functionality while sources remain together in
`src/`:

| Topic | Useful starting points |
| --- | --- |
| Core utilities and data structures <!--! (\ref f_core "API reference") --> | `mo_kind`, `mo_utils`, `mo_dag`, `mo_cli`, `mo_logging`, `mo_string`. |
| Spatial data and regridding <!--! (\ref f_spatial "API reference") --> | `mo_grid`, `mo_grid_scaler`, `mo_points`, `mo_spatial_index`, `mo_tdigest_grid`. |
| Dates and time series <!--! (\ref f_time "API reference") --> | `mo_datetime`, `mo_timeseries`, `mo_temporal_aggregation`. |
| File I/O and operating system support <!--! (\ref f_io "API reference") --> | `mo_io`, `mo_csv`, `mo_netcdf`, `mo_grid_io`, `mo_points_io`, `mo_os`. |
| Statistics and numerical methods <!--! (\ref f_statistics "API reference") --> | `mo_moment`, `mo_errormeasures`, `mo_kernel`, `mo_polynomial`, `mo_rng`, `mo_tdigest`. |
| Optimization and sampling <!--! (\ref f_optimization "API reference") --> | `mo_optimizee`, `mo_opt_eval_utils`, `mo_sce`, `mo_mcmc`, `mo_padds`, `mo_sensitivity`. |

Read the affected module, its callers, its tests, and a related example before
choosing a signature. `mo_grid_helper.F90` shows stateless helpers;
`mo_spatial_index.f90` shows a type with cached state. Keep compatibility and
scientific conventions explicit when changing either style of API.

## Add or extend public functionality

Use a `mo_*` module under `src/`, keep implementation details private, and export
the intended procedures, types, and constants explicitly. Use `mo_kind` kinds in
public numeric arguments and results. Prefer existing abstractions and helpers
for messages, strings, datasets, grids, and time axes.

Follow a nearby module's header, preserving actual authorship and donor licenses.
Its `\file` name must match the source filename and case. Use `\copybrief` for
the file summary. Keep the full description and original notices in the module
block. Add the appropriate `\ingroup` immediately before the module declaration.
Document a procedure's meaning, units, optional defaults, shapes, and error
contract. Use `!<` beside each dummy declaration to document it, including in
abstract interfaces. Give a generic interface a summary of the shared contract
and explain how its overloads differ where relevant. Document the arguments on
each specific procedure. Explain who owns any persistent storage and when it
becomes invalid.

New ordinary `mo_*.f90`/`mo_*.F90` modules are discovered by
`src/CMakeLists.txt`; reconfigure CMake to pick them up. Register new C helpers
with `target_sources`. A feature controlled by NetCDF or optimization options
also needs source exclusions and corresponding test exclusions. Keep changes to
those lists in the same patch as the new source.

For C bindings, use interoperable kinds and `iso_c_binding`; define buffer
capacity, null termination, and error/status handling explicitly. NetCDF APIs
build on NetCDF-C through `mo_netcdf_wrapper` and its `ncw_*` procedures. Follow
the existing dataset layers when adding higher-level I/O.

## Work with generated modules

If a module has a `.fypp` source, edit that template. The checked-in `.f90` is a
generated fallback used when Fypp is unavailable and is also read by Doxygen.
Commit the template and its regenerated output together.

The normal build uses `-DVERSION90`; `src/common.fypp` supplies kinds and rank
limits. Regenerate a changed template from the repository root, for example:

```bash
fypp -DVERSION90 src/mo_grid_io.fypp src/mo_grid_io.f90
```

Use the same command for each affected template. If changing shared definitions
in `common.fypp`, regenerate all template-backed modules. Review the output
diff for unrelated changes. Builds using `CMAKE_MAXIMUM_RANK` pass that rank as
`MAXRANK` instead; retain the checked-in fallback's normal configuration unless
intentionally changing it.

New templates must be added to the Fypp source list and the fallback-source
exclusion lists in `src/CMakeLists.txt`. CMake writes its generated sources into
the build tree, so an ordinary build does not refresh the tracked fallback files.

## Preserve data and ownership contracts

A `grid_t` owns geometry, orientation, and an active-cell mask. Gridded values
may be full `(nx, ny)` arrays or packed active cells of length `grid%ncells`.
Packing follows Fortran `(x, y)` order with the first index varying fastest;
different masks give different packed indices. Use the grid helpers to retain
that mapping:

```fortran
! field_xy and packed are already allocated for the grid.
call grid%pack_into(field_xy, packed)
call grid%unpack_into(packed, field_xy)
```

Grid derivation accepts `llcorner=[xll, yll]` in grid coordinates and
`dims=[nx, ny]` in target cell counts on every `gen_*grid` and `derive_*grid`
entrypoint. The origin defaults to the source lower-left corner, and displacement
must remain an integer number of fine cells. Offsets are derived internally for
index mapping. For example:

```fortran
call source%gen_grid(target, target_resolution=resolution, &
  llcorner=[xll, yll], dims=[nx, ny], estimate_aux=.false.)
```

With `dims`, the requested rectangle is used directly: source cells may be cropped,
and target cells are active wherever they overlap active source cells. Unsupported
padding stays inactive. Without `dims`, derivation keeps the requested/default
origin and chooses the smallest dimensions covering the complete source rectangle.
An origin excluding source cells is rejected.

Use `source%mask_extent` to determine dimensions covering complete active source
cells before deriving a grid:

```fortran
! Keep the source lower-left corner.
call source%mask_extent(resolution, dims)

! Find the smallest rectangle around the active mask.
call source%mask_extent(resolution, dims, llcorner=corner)
call source%gen_grid(target, target_resolution=resolution, llcorner=corner, dims=dims)

! Keep a specific lower-left corner.
call source%mask_extent(resolution, dims, origin=corner)
```

Requesting `llcorner` without `origin` selects and returns the exact geographic
lower-left corner of the active mask bounding box, independent of row storage
direction. Supplying neither retains the source origin. Supplying `origin` fixes
the corner; it is also returned through `llcorner` if requested. Dimensions round
up to whole target cells from that corner. An empty mask uses full source bounds.
The helper validates integer resolution ratios, fine-cell alignment, coverage of
all required source cells, and representable dimensions; optional `tol` has the
same meaning as in grid derivation. It does not constrain auxiliary estimation.
For nonperiodic sources, the automatically chosen mask rectangle supports
auxiliary estimation, including partial coarse edge cells. A fixed origin can
introduce unsupported padding; periodic longitude restrictions are described below.

Use `estimate_aux=.false.` to allow padding with no source overlap. With auxiliary
estimation enabled, every coarse output cell must overlap the source rectangle,
and the entire fine output rectangle must lie inside the source. Cropping is
supported when source coordinates cover the output.

Periodic longitude seam wrapping is not implemented by the scaler or grid
derivation. A periodic source can supply a shifted regional target inside its
stored longitude interval; matching periodic states are not required. The scaler
rejects active target cells whose complete longitude footprint extends outside
that interval, including partially overlapping coarse cells, even with
`fill_missing=.true.`. Inactive regional target padding is permitted. Two global
periodic grids must share their longitude interval.

Derivation from a periodic source rejects any requested rectangle extending
outside the source longitude interval, including inactive padding and
`estimate_aux=.false.`. Latitude padding follows the ordinary rules. Without
`dims`, the output retains the complete 360-degree longitude extent and the
resolution must be compatible with that extent. Explicit dimensions may select a
regional rectangle inside the interval. `mask_extent` still returns ordinary
bounding-box geometry; target-cell rounding may yield longitude padding rejected
by derivation from a periodic source.

Point values follow the point set's ordering, and a spatial mapping must preserve
the correspondence between coordinates, IDs, and values. A regridder or index
caches information derived from its source and destination support; rebuild it
when that support changes. Keep owning grids and point sets alive for as long as
another object borrows them.

Time-series code distinguishes instants from intervals and interval means from
interval sums. Preserve time units, bounds, timestamp location, and nodata
handling when changing temporal I/O or resampling. Read the corresponding tests
before modifying those conversions.

FORCES diagnostics use one module-level `use mo_forces_message, only: ...` import
per consuming module; remove repeated procedure-level imports when extending a
module. The wrappers supply the `forces` scope without changing application
message defaults. Keep the dependency direction from foundations through
`mo_logging`, `mo_message` and `mo_forces_message` to diagnostic callers. Logger
internals must not depend on higher-level string, append, or OS utilities.
Plain CLI presentation and scientific data-file output retain dedicated writers.
For message defaults, visibility, routing and CLI logger options, see the
[user guide](user-guide.md).

Import only the required routines **once at module level**:

```fortran
module mo_example
  use mo_forces_message, only: message, error_message
  implicit none
contains
  subroutine report_input()
    call message("Reading input")                   ! [forces] Reading input
  end subroutine report_input
end module mo_example
```

Keep all parts of a diagnostic at the same severity, including follow-up details;
combine a fatal explanation into one terminating call when possible. Ordinary
conditional message calls use `if (condition) &` followed by `call ...` on the
next line. Logging macros require block IF guards because their expansion
contains its own IF. Prefer source lines within 132 columns and break outside
character literals; use complete concatenated literals if a string must be split.

Follow each type's existing initialization, reset, close, and destruction API.
Do not reallocate storage while another object points into it. A copied derived
type with pointer components retains aliases to the same targets. Prepare
reusable scratch outside repeated numerical work and keep thread-called kernels
reentrant. Preserve units and numerical order unless the change explicitly
requires different scientific behavior.

## Add regression coverage

Name standalone Fortran suites `test_mo_feature.f90`. Place them in
`tests/test_core/`, `tests/test_optimization/`, or `tests/test_netcdf/` according
to their build requirements.
Optimization suites that require NetCDF enabled or disabled go in the `netcdf/`
or `no_netcdf/` subdirectory of `tests/test_optimization/`. CMake discovers suites in
each enabled directory and uses the basename as the CTest name. Reconfigure
after adding a suite.

Place error driver programs in `tests/errors/` and use the `error_mo_` prefix.
List fatal cases and their expected diagnostics in the driver's `_cases.cmake`
file, using one `case|diagnostic` entry per case.
Place logging, CLI, and test framework checks in `tests/checks/` and use
the `check_mo_` prefix. Use the same prefixes for their CTest entries and
append a case name for cases registered individually. Keep input fixtures in
`tests/files/`.

Put test cases in the program's `contains` section and pass each case to
`suite%run`. Keep mutable fixtures and scratch variables local to their cases.
Use `parameter` constants for shared inputs. Flang 20 can emit stack trampolines
for internal callbacks that capture mutable program variables.

Use `suite%set_fixture(setup=prepare, teardown=cleanup)` when several cases
share setup and teardown. Each hook receives the active `test_case`. A failed
setup skips the case body, and teardown still runs before failures are counted.
Calling `suite%set_fixture()` clears both hooks. Keep suite-wide initialization
and cleanup in the test program, with cleanup before `suite%finish()`.

Use `assert_greater`, `assert_greater_equal`, `assert_less`, and
`assert_less_equal` to compare each numeric value against a scalar bound or the
corresponding element of a matching-shape bound. Both operands must have the
same kind. The diagnostic reports the operator, bound, and actual value at the
first mismatch in Fortran array order. NaN operands fail the check.

Check meaningful behavior: supported kinds and ranks, boundary conditions,
optional arguments, masks and ordering, nodata, repeated initialization, and
ownership lifetimes affected by the change. Numerical refactors need comparison
with pre-change output or an independent reference and justified tolerances.
For a fatal error path, check termination and the expected diagnostic in an
isolated process.

Compilation and test execution require an explicit user request in an agent
session. Use the installation and execution commands below when authorized.

Choose validation to match the change:

| Change | Checks when authorized |
| --- | --- |
| Prose or guidance | Review the diff, links, paths, and commands. |
| Public numerical behavior | Debug build and affected suites, with independent numerical checks. |
| Template, kind, or rank changes | Regenerate fallbacks, inspect diffs, and exercise affected generic variants. |
| Optional-feature or C backend changes | Build the affected enabled/disabled configuration and check relevant platform paths. |
| OpenMP behavior | Exercise affected suites with one and multiple threads, compare results, and check serial fallback. |
| Documentation structure or PDF support | Generate Doxygen and inspect affected links/warnings; compile the PDF when its infrastructure changes. |

For OpenMP checks, use a separate build directory so the serial configuration is
retained:

```bash
cmake -S . -B build_openmp -DCMAKE_BUILD_TYPE=Debug \
  -DFORCES_BUILD_TESTING=ON -DFORCES_WITH_OpenMP=ON
cmake --build build_openmp --parallel 4
OMP_NUM_THREADS=1 ctest --test-dir build_openmp --output-on-failure -R '^test_mo_utils$'
OMP_NUM_THREADS=4 ctest --test-dir build_openmp --output-on-failure -R '^test_mo_utils$'
```

Ensure the selected cases actually enter parallel work. Preserve barriers and
data dependencies, use disjoint writes, and keep serial builds working. Keep the
full compiler, Release, and coverage matrix in CI rather than repeating it for
every local change.

## Running tests

Enable the standalone Fortran suites with `FORCES_BUILD_TESTING=ON`.

```bash
cmake -B build -DCMAKE_BUILD_TYPE=Debug -DFORCES_BUILD_TESTING=ON
cmake --build build --parallel
ctest --test-dir build --output-on-failure
```

Build and run a single suite using its target name and `ctest -R`.

```bash
cmake --build build --parallel --target test_mo_append
ctest --test-dir build --output-on-failure -R '^test_mo_append$'
```

The NetCDF and optimization build options determine which suites and cases are
available. Check and error drivers have their own build targets. Select their
CTest entries with `-R '^check_mo_'` or `-R '^error_mo_'`, and select unit suites
with `-R '^test_mo_'`. Use `ctest --test-dir build -N` to list registered names.

## Coverage reports

Coverage uses a serial GNU Debug build. Install LCOV 2.0 or
newer (`lcov` and `genhtml`) and Python's `lcov_cobertura` before collecting reports.
Use the `gcov` executable matching the compiler's GCC version; set CMake's
`GCOV_PATH` if the default differs.

```bash
cmake -S . -B build_coverage -DCMAKE_BUILD_TYPE=Debug \
  -DFORCES_BUILD_TESTING=ON -DFORCES_WITH_COVERAGE=ON \
  -DFORCES_WITH_OpenMP=OFF
cmake --build build_coverage --parallel 4
cmake --build build_coverage --target coverage
mkdir -p coverage
cp -a build_coverage/coverage/. coverage/
lcov --rc check_data_consistency=0 --add-tracefile build_coverage/coverage.info \
  --substitute "s#^(\Q$PWD\E|\Q$(pwd -P)\E)/##" --output-file coverage/coverage.info
lcov_cobertura coverage/coverage.info --base-dir . --output coverage/coverage.xml
```

The `coverage` target runs CTest and retains unexecuted compiled code in its LCOV
baseline. It excludes test sources, external files, and build-tree sources.
Function/line consistency checks are disabled because GNU Fortran can map distinct
functions to overlapping source lines; the original counters are retained.
Report normalization strips both logical and physical checkout prefixes while
preserving Fortran filename case. The commands stage HTML, LCOV, and Cobertura XML
under `coverage/`; open `coverage/index.html` for the HTML report.

GitLab's `coverage` job uses `chs-fortran-conda/0.6.0` and exposes the HTML report as
a CI artifact. It supplies the pipeline's coverage percentage and uses Cobertura
XML for merge-request diff annotations.
The `conditional_coverage` job repeats coverage with NetCDF and optimization
disabled, using a separate build directory and artifact archive. Coverage stays
in the CI artifacts. Artifact expiry uses the GitLab instance default and the
project's latest-successful-artifact policy.

To check the reduced-feature configuration locally:

```bash
cmake -S . -B build_coverage_conditional -DCMAKE_BUILD_TYPE=Debug \
  -DFORCES_BUILD_TESTING=ON -DFORCES_WITH_COVERAGE=ON \
  -DFORCES_WITH_OpenMP=OFF -DFORCES_WITH_NETCDF=OFF -DFORCES_WITH_OPTIMIZATION=OFF
cmake --build build_coverage_conditional --parallel 4
cmake --build build_coverage_conditional --target coverage
```

The GitHub Coverage workflow uses GNU Fortran 13 and retains coverage artifacts
for 14 days. It uploads LCOV through the Coveralls
GitHub Action using the built-in GitHub token. Enable the FORCES GitHub mirror in
Coveralls to receive reports; no additional repository token secret is needed.

## Maintain documentation and examples

Define topic and directory descriptions in `doc/directories.dox`. Keep the six
functional topics independent of the physical source layout. Attach C helpers
and headers to the relevant topic, and preserve public module memberships in
generated fallbacks as well as their templates.

Document a Fortran derived type with a `\brief` block immediately above
its declaration. Doxygen infers the type and its module from the declaration.
An explicit `\class` command can cause a derived type to be exported as a
module in the tag file.

When a module makes a name imported with `use` public, list it in a
`\par Public re-exports` section on that module's page. Doxygen indexes the
original declaration. Use its qualified name as the link target and the
name callers can import as the link label. For example, callers can use
`use mo_grid, only: read_ascii_grid`, and the `mo_grid` documentation links
to the routine in `mo_grid_helper`.

```fortran
!! \par Public re-exports
!! For ASCII grid I/O, use \ref mo_grid_helper::read_ascii_grid "read_ascii_grid".
```

Keep the section in sync with the public exports. State any feature
requirements, such as NetCDF support, and use the local public name as the
label when the import is renamed.

An example needs three linked descriptions: `\file` and `\example` blocks each
copy the program's documentation, while the program block describes what it does:

```fortran
!> \file    02_dag/02_branching.f90
!> \copydoc dag_branching
!> \sa \ref 02_dag/02_branching.f90 "Full example with source code"

!> \example 02_dag/02_branching.f90
!> \details \copydoc dag_branching

!> \brief Demonstrate level sorting of a branching graph.
program dag_branching
```

Use `\details \copydoc` in the `\example` block so the combined page renders
the copied brief once. Use paths relative to `examples/` and exact filename
case. Describe input files, outputs, and optional dependencies. `FORCES_EXE`
selects the source to build as `main`. Run examples that read fixtures from the
repository root.
Use the combined example page for links from guides and directory descriptions.
The [Examples overview](../examples/README.md) describes the folders and how to
build and run a program. The Examples page in Doxygen displays one program list
per folder. Update the lists in `doc/directories.dox` when adding an example so
the overview and directory references share the same links. Doxygen generates
the Program index from `\example` entries. Topic pages can highlight relevant
examples.

Use the [documentation guide](documentation-guide.md) for the pinned Doxygen
environment, HTML/PDF commands, system TeX dependencies and publishing workflows.
Inspect affected topic pages, example links and Doxygen warnings. Keep the
vendored theme unchanged except during an intentional dependency update. Exclude
generated HTML, PDFs, logs, build products and runtime outputs from commits;
retain factual attribution and existing fixture data.

For an application template with tests, documentation and modules, see the
[Fortran Template](https://git.ufz.de/chs/fortran-template).
