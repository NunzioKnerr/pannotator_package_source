# pannotator (version 1.1.1)

* Fixed large KMZ panoramas failing in Pannellum when Chromium cannot write its disk cache. Temporary runtime files now return `Cache-Control: no-store`, and both bundled viewers use ArrayBuffer downloads before reading image metadata. Original images retain their resolution.
* Added `Load Project YAML` to Settings so `.yaml` and `.yml` projects can be opened without restarting R. The app reloads with the selected project, which remains active across page and layout reloads. Invalid files leave the current project active and show an inline error.
* Added Home alongside local and mapped Windows drive letters in project load and export dialogs. Windows drive discovery no longer depends on WMIC, volume labels, or PowerShell profiles.
* Fixed relative `projectFolder` paths to resolve from the YAML file's directory. Lookup CSV, help PDF, and annotation paths now support relative and absolute references consistently, and settings saves preserve relative `projectFolder` values.
* Fixed help buttons to serve the selected project's cached PDFs, including files outside the project folder, and clear stale cached files when a source is missing.
* Map and image display changes now clear the current KMZ workspace when `Apply Changes` is clicked, so reopening the KMZ rebuilds its layers with the updated settings.
* Updated the development launcher to use `golem_wd` instead of golem's deprecated `pkg` argument, removed an empty argument that blocked golem's startup checker, and increased the development upload limit to 20,000 MiB.
* Updated the README, vignette, function help, and in-app guidance, and added tests for project loading, file browsing, path handling, and workspace resets.

# pannotator (version 1.1.0)

* Refactored the app shell into a modular workspace with dedicated Mapping, Image, Annotation, and Annotation Table panels.
* Added a persistent Settings workflow that can render below the workspace or in a left/right drawer, with updated layout schematics and single-scroll drawer behavior.
* Reworked Main Settings into accordion sections and moved shared actions and notices above the settings tabs.
* Added editable lookup and username table workflows in Settings using `rhandsontable`, with lookup accordions and on-demand table loading.
* Added a full-width Annotation Table panel for reviewing and editing annotation records in one place.
* Added project YAML export from Settings, including support for launching with `run_app(projectSettingsFile = ...)` and an export-only Google Maps API key for project YAML files.
* Added ExifTool dependency checks and install support in Settings, plus KMZ loading guards when ExifTool is unavailable.
* Replaced popup-driven guidance with persistent inline notices and tour-ready UI structure.
* Improved panel layout behavior, equal-height top panels, annotation card controls, drawer styling, and KMZ runtime file handling.
* Added the `sourcekmz` field to annotation records and exports so annotations record which KMZ file each image came from.
* Replaced `magrittr`, `stringr`, and `readr` usage with native pipe and base R helpers where practical.
* Expanded automated tests and updated the vignette text to reflect the current settings and panel workflow.

# pannotator (version 1.0.1)

* Replaced leaflet.extras dependency.
* Reordered new dropdowns to appear at top.
* Changed load kmz button to use different progress bar saving screen space.

# pannotator (version 1.0.0.4)

* Initial CRAN submission.
