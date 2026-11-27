## GTFSwizard 1.2.3

Development source and documentation prepared on 2026-11-27. CRAN version
1.2.2 remains the release from which this update is being prepared.

This is a patch update to CRAN version 1.2.2. `get_frequency()` now defaults to
`method = "by_route"`. An invalid method warns and falls back to the same route
aggregation. Explicit `method = "by_trip"` calls retain their behavior. NEWS,
help, examples, the cheat sheets and the service-analysis vignette explain the
migration and trip-template departure counts for frequency-based feeds.

The development revision also consolidates frequency and duration plotting
methods, adds public fleet, speed and dwell-time plots, and reuses those plots
in the dashboard. Three previous plotting names remain as deprecated wrappers
with explicit replacement warnings; their plotting behavior is retained.

The license and maintainer are unchanged.

## Test environment

macOS arm64, R 4.6.2 (2026-10-29). The November 18 check environment was
macOS Tahoe 26.6.2 with Pandoc 3.10 and HTML Tidy 5.8.0 configured.

## Previous verification (2026-11-18, before the plotting API revision)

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

## Plotting revision verification (2026-11-27)

The full test suite completed with 508 passes, 0 failures, 0 warnings and
0 skips. After refining single-observation line plots for Plotly compatibility,
the affected plotting and dashboard tests were rerun: 148 passes, 0 failures,
0 warnings and 0 skips. Deprecated wrappers are tested for both their warning
and equivalence to the replacement plot data. Public plot methods, weights,
direction handling, input validation and dashboard outputs are covered.

All 54 help files passed Rd validation, and a static code-reference audit
found no undefined references. R CMD check has not been run for this plotting
revision, at the maintainer's request; the check results above are historical.
The pkgdown website was rebuilt successfully for this revision, including the
new reference pages, deprecated-function replacements, and updated vignettes.
Preparation dates, method tables, observational units and migration examples
were synchronized across README, NEWS, package help, vignettes, cheat sheets,
and the website. The embedded AMB calendar remains complete (2017-2026).
The documentation-only refresh rebuilt all five vignettes and the source
archive successfully with R CMD build. The refreshed archive is 3,758,050 bytes.
This build is not an R CMD check result.
