# GTFSwizard 1.2.3 release verification

## Absolute speed-setting verification (2026-11-27)

The full test suite passed 561 assertions, with 0 failures, 0 errors, 0 warnings
and 0 skips after adding `set_speed()` and shared speed-time propagation.
Coverage includes absolute running speeds, shape and straight distances,
trip/stop selection, dwell preservation, input row order, repeated stops,
frequency templates, missing/zero distances, input validation and time wrapping.
The refactored `edit_speed()` matched the previous implementation in 40 cases.

All 55 help files passed Rd validation and the pkgdown reference index passed.
R CMD build completed with all five rendered vignettes. The archive matches
the current R, help, test, vignette and installed-documentation sources.
The rebuilt local site passed local-link checks across 78 HTML pages.
No R CMD check was run for this revision.

The current local archive is `GTFSwizard_1.2.3.tar.gz`.
SHA-256: 214972a6bdb10ba42d42e581ac26ee497b364767b53c56c9e4461b8361d52ddd

## Import repair default (2026-11-27)

`read_gtfs()` now defaults to `repair = "none"`. Historical reference cleanup
requires explicit `repair = "legacy"`. The defaults of `as_wizardgtfs()` and
`create_gtfs()` are unchanged. Targeted GTFS-integrity, UTF-16, file-dialog and
repair-default tests passed without failures or unexpected warnings. Regression
coverage checks rejection of missing stops and short trips, explicit opt-in
cleanup, repair reporting, and preservation of the input ZIP checksum.
No R CMD check was run for this change.

## Earlier plotting revision (2026-11-27)

Development documentation now covers the unified frequency and duration API,
public fleet/speed/dwell plots, and three deprecated compatibility wrappers.
Preparation dates are synchronized to 2026-11-27; the version remains 1.2.3.
The full suite passed 508 assertions; after the single-point Plotly refinement,
the affected plotting/dashboard subset passed 148 assertions. Both runs had
zero failures, warnings or skips. All 54 help files passed Rd validation.

R CMD check has not been run for this revision, at the maintainer's request.
The November 18 checks, archive and hash in the historical section are not
verification of the current plotting revision. The embedded AMB dataset
retains all 2017-2026 dates.

### Current documentation archive (2026-11-27)

R CMD build completed successfully, including rebuilding all five vignettes.
The website was rebuilt with pkgdown; preparation dates, guide links and all
eight README/homepage badges were verified. All 54 help files passed validation.
No R CMD check was run.

Archive: `GTFSwizard_1.2.3.tar.gz` (3,758,050 bytes).

SHA-256: `051af9d90215d2c57db9818529c3e2e6df5b26b03b1b7a615acd41bbc699b986`

## Previous development verification (2026-11-18)

Prepared locally on 2026-11-18. `get_frequency()` defaults and invalid-method
fallbacks now use `by_route`. Callers requiring trip-template departure counts
must request `method = "by_trip"` explicitly.

macOS Tahoe 26.6.2, arm64, R 4.6.2 (2026-10-29), on 2026-11-18.
Pandoc 3.10 and HTML Tidy 5.8.0 were configured.

### Historical R CMD check results

`R CMD check --as-cran --run-donttest` completed with
**0 errors, 0 warnings and 0 notes**. The full test suite ran with
`NOT_CRAN=true`: **436 passes, 0 failures, 0 warnings and 0 skips**.

Both cheat sheets were updated after the full-check archive was built. A final
archive was rebuilt and checked with `--as-cran --run-donttest --no-tests`,
also with 0 errors, 0 warnings and 0 notes. The R code, tests, help and vignette
sources are identical between the two archives. The final archive matches the
then-current working tree, including both cheat sheets.

CRAN incoming checks and system-clock verification were disabled for these
local runs. All suggested packages were required. No Windows, Linux or R-devel
result is claimed.

All five vignettes rebuilt successfully. Both PDF and HTML manuals passed.
The pkgdown site was rebuilt, and all 73 HTML pages passed local-link checks.

### Previous archive (2026-11-18)

`GTFSwizard_1.2.3.tar.gz`

SHA-256: 870d22a20adbce7542cfd4cc3e9446004b6cdfa10775589b85399d617b964269

Full test-check logs are in `GTFSwizard-1.2.3.Rcheck/`. Final documentation-check
logs are in `GTFSwizard-1.2.3-docs.Rcheck/`. That archive included all five
rendered vignettes and both updated cheat sheets. Neither check modified Git
history or submitted a release.

## Previous 1.2.2 verification history



## Latest maintainer check

On 2026-11-17 the maintainer ran the following from R.app on macOS arm64
with R 4.6.2, Pandoc 3.10 and HTML Tidy 5.8.0 configured:

```r
Sys.setenv(RSTUDIO_PANDOC = "/opt/homebrew/bin",
           R_TIDYCMD = "/opt/homebrew/bin/tidy")
devtools::check(pkg = "path/to/GTFSwizard", args = "--as-cran",
                run_dont_test = TRUE)
```

The supplied console log reports successful vignette creation and a final
result of **0 errors, 0 warnings and 0 notes**, in 3 minutes 13 seconds.
This run used `NOT_CRAN=true`, disabled both CRAN incoming checks and set
`_R_CHECK_FORCE_SUGGESTS_=FALSE`. Its console summary does not provide an
assertion count. The count below belongs to the earlier independent check.

## Earlier independent archive verification

Verified on 2026-11-17 with R 4.6.2, macOS Tahoe 26.6.2, arm64.

- `R CMD build` completed with all five rendered vignettes.
- The source archive passed `R CMD check --as-cran --run-donttest` with
  0 errors, 0 warnings and 1 environment-related note.
- Tests ran with `NOT_CRAN=true`: 425 passes, 0 failures, 0 warnings, 0 skips.
- Static code analysis, S3 consistency, namespace loading, dataset checks,
  Rd validation, examples, vignette rebuilding and the PDF manual passed.
- The note reports that macOS HTML Tidy (2006) is too old for HTML-manual
  validation. The check skipped that validation. This predates the maintainer installing HTML Tidy 5.8.0.
- Network-dependent CRAN incoming checks and system-clock verification were
  disabled for this local run. Dependencies were checked with all suggested
  packages required. No Windows, Linux or R-devel result is claimed.
- The pkgdown reference index passed. The site rebuilt successfully, with
  73 HTML pages and no missing relative link targets.
- Routing matched the previous implementation in 32 comparisons, covering
  scheduled and frequency-based service, two dates, both routing directions,
  and all four journey-retention modes.
- Fresh source archive contents match the current R, man, vignettes and tests
  files. The archive excludes raw feed ZIP files and development output.

Earlier project decisions on service-pattern definitions, dataset documentation,
licensing, citation and generated S3 exports were included in this verification.

## Earlier verified archive

`GTFSwizard_1.2.2.tar.gz`

SHA-256: 4a4debda637044dacf3a558c338dc661f614463c45a2a39e39c9aa6b84642cb2

## Earlier independent check configuration

```sh
R CMD build <package-source-directory>
env NOT_CRAN=true _R_CHECK_CRAN_INCOMING_=false \
  _R_CHECK_CRAN_INCOMING_REMOTE_=false _R_CHECK_SYSTEM_CLOCK_=false \
  _R_CHECK_FORCE_SUGGESTS_=true \
  R CMD check --as-cran --run-donttest GTFSwizard_1.2.2.tar.gz
```

The checked archive and full check logs are available in the package working
folder as `GTFSwizard_1.2.2.tar.gz` and `GTFSwizard.Rcheck/`.
The local documentation in `docs/` is ready for the existing GitHub Pages
workflow, which builds and deploys on a push to `main`.

Direct app access to the other project conversations failed. Relevant earlier
requirements were recovered through personal-context retrieval.

The updated read-function help, getting-started and validation guides, homepage
and NEWS pages were rebuilt locally. The pkgdown reference index and read-function
Rd validation passed.
