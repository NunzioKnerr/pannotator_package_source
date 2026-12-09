## Resubmission

This is an updated resubmission of an archived package.

The earlier archive was caused by the dependency on the archived package
`leaflet.extras`. That dependency has been removed and the related map behavior
has been reworked using supported packages.

## Release 1.1.1 summary

This release builds on the modular workspace and persistent Settings workflow
described in the 1.1.0 release notes. The latest changes include:

* Added GUI project YAML loading alongside `run_app(projectSettingsFile = ...)`,
  with validation and consistent project selection across reloads.
* Added Home alongside local and mapped Windows drives in project file dialogs,
  using drive discovery independent of WMIC and PowerShell profiles.
* Fixed relative project paths to resolve from the YAML directory, with consistent
  relative and absolute lookup, help, and annotation paths. Settings saves retain
  relative `projectFolder` values.
* Fixed project help PDF serving and clearing of stale cached help files.
* Apply Changes now resets the KMZ workspace for map and image display changes
  so the next KMZ load rebuilds the layers with the new settings.
* Replaced the deprecated golem `pkg` argument with `golem_wd` in the development
  launcher and fixed its startup code check.
* Updated the README, vignette, function help, in-app guidance, and test-running
  instructions; expanded tests for project loading and path handling.

## Check status

Before final submission, `devtools::check()` should be rerun once more so the
exact `R CMD check` summary in this file reflects the final submission state.

Latest local test validation (4 December 2026):

* `testthat::test_local('.')` passes.
* Test status: 461 assertions passed, 0 failures, 1 expected non-interactive skip.
* The skipped test requires an interactive R session to launch the app.
* Regenerated the README and `run_app()` help, and rendered the vignette with
  all 12 figures embedded. Package and golem metadata both report version 1.1.1.

These results are not a completed CRAN submission check. The final `R CMD check`
results still need to be recorded before submission.
