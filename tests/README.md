# Running the Tests

Run the local test suite from the package source directory:

```r
testthat::test_local(".")
```

Install the package dependencies and the packages listed under `Suggests` in `DESCRIPTION` before running the suite. A focused run can select related test files:

```r
testthat::test_local(".", filter = "project-settings|project-relative-paths|file-picker-roots|panorama-loading")
```

The tests cover the workspace panels, settings and lookup editors, annotation data, ExifTool checks, project YAML loading and export, relative and absolute project paths, and file-picker roots. Project-path tests use temporary fixtures rather than user projects.

The interactive app-launch check is expected to skip in a non-interactive R session. A passing unit test run does not replace a live browser check of app startup, project loading, and file selection.

The panorama tests check temporary-image response headers and binary bytes over
localhost HTTP, app callbacks and options, project reloads, and legacy resource
mapping cleanup. Public resources retain their normal caching behavior.

On the Windows development machine, `node dev/check-panorama-loading.cjs`
installs this source into a temporary R library and uploads the Black Mountain
KMZ in an isolated Chromium window with disk caching enabled. It checks all
five panoramas and their response headers, and writes the results under `dev/`.
The script documents environment overrides for the local R, library, runtime,
and KMZ paths. It does not replace the installed package in your normal library.

To keep default configuration and data writes separate from normal user files, start a fresh R session and set temporary roots before loading or testing the package:

```r
test_root <- tempfile("pannotator-tests-")
dir.create(test_root)
Sys.setenv(
  R_USER_CONFIG_DIR = file.path(test_root, "config"),
  R_USER_DATA_DIR = file.path(test_root, "data")
)
testthat::test_local(".")
```

This guide replaces the generated coverage report from October 2024. No new coverage percentages have been calculated for this release. With the optional `covr` package installed, generate a fresh report before making coverage claims:

```r
covr::package_coverage()
```

With `devtools` installed, run the package checks separately before preparing a release:

```r
devtools::check()
```
