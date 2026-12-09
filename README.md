
<!-- README.md is generated from README.Rmd. Please edit that file -->

# `{pannotator}`

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![Codecov test
coverage](https://codecov.io/gh/NunzioKnerr/pannotator/graph/badge.svg)](https://app.codecov.io/gh/NunzioKnerr/pannotator)

<!-- badges: end -->

## pannotator

The Panospheric Image Annotator in R (pannotator) software package
provides an easy-to-use interface for visualising 360 degree camera
images on satellite imagery and annotating the images with data selected
from user-defined drop-down menus. It is designed for use in ecological
and biogeographical research but can be used to extract data from any
spatially explicit 360 degree camera imagery.

The current app includes:

- a modular workspace with Mapping, Image, Annotation, and Annotation
  Table panels
- persistent Settings that can sit below the workspace or open in a
  left/right drawer
- editable lookup and username `.csv` tables in Settings
- project YAML loading and complete project-folder export in Settings,
  plus startup loading with `run_app(projectSettingsFile = ...)`
- Home and local or mapped Windows drive locations in project file
  dialogs
- relative and absolute paths for project folders, lookup CSVs, help
  PDFs, and annotations
- ExifTool status/install helpers in Settings
- annotation exports that include a `sourcekmz` field

For a fuller walkthrough of setup, configuration, annotation workflows,
and export options, see the package vignette.

Version 1.1.1 adds GUI project loading and fixes project paths, drive
discovery, and the application of map and image display settings. See
[NEWS.md](NEWS.md) for the release history.

## Installation

### Minimum Requirements

To use this package, please ensure your system meets the following
minimum requirements:

- **R version**: 4.4.0 or higher

RStudio is optional; the app runs in a web browser. The app uses Shiny
and the other R dependencies listed in `DESCRIPTION`.

ExifTool by Phil Harvey ([Exiftool.org](https://exiftool.org/)) is
required to read image metadata from KMZ files. Open **Settings \>
System Dependencies** to check its status or install it before loading a
KMZ. It can also be installed from R:

``` r
exiftoolr::install_exiftool()
```

## Running the Package

To run the application use the following code.

``` r

library(pannotator)

# Increase the upload limit when working with large KMZ files (example: 9,000 MiB).
options(shiny.maxRequestSize = 9000 * 1024^2)

run_app()

# Optional: launch with a project-specific YAML file exported from Settings
# run_app(projectSettingsFile = "C:/path/to/project.yml")
```

By default `run_app()` uses the regular user settings created by the
package. If you export a project YAML from the Settings panel you can
pass it back into `run_app(projectSettingsFile = ...)` to reopen the app
with project-specific layout, lookup, and map/image settings.

You can also choose **Settings \> Project Settings \> Load Project
YAML** and select a `.yaml` or `.yml` file. The app reloads with the
selected project’s settings and supporting files. Reopen your KMZ to
continue annotating.

Use the file dialog’s location dropdown to browse Home or a detected
drive. On Windows this includes local and mapped drive letters available
to the R session. A file that fails validation leaves the current
project active.

In project YAML, a relative `projectFolder` is resolved from the YAML
file’s directory. Use `"."` when the project files are beside the YAML.
Lookup CSV, help PDF, and annotation paths are resolved from
`projectFolder`; absolute paths are also supported. Saving Settings
preserves a relative `projectFolder`.

``` yaml
projectFolder: "."
usernameLookupFile: username_lookup.csv
lookup1CsvFile: lookup1.csv
lookup1HelpFile: help1.pdf
annotationsFile: userAnnotations.rds
mapPanelSource: Esri.WorldImagery
mapAPIKey: ""
```

Esri World Imagery is the default basemap and does not need a Google
Maps API key. If Google Maps is needed for a project, the optional
export field writes its key only to the exported YAML.

Choose **Settings \> Project Settings \> Export All Project Files** to
save a YAML file together with lookup CSVs, help PDFs, and the current
annotations RDS. The exported YAML points to the export folder. To move
that folder to another computer, set its `projectFolder` to `"."` so it
resolves beside the YAML, then keep those files together.

## Applying Settings Changes

Click **Apply Changes** after editing settings. Panel width and Settings
placement changes reload the page. Lookup changes and map or image
display changes clear the current KMZ workspace; reopen the KMZ to
rebuild the choices and layers. Saved annotations remain available.
Lookup validation checks the currently loaded annotations and blocks
changes that remove or disable values in use. For a project with saved
annotations, select a user before editing lookup tables so those
annotations are loaded for validation.

## Help Vignette

If you want help you can find it using the following code:

``` r

vignette('pannotator', package = 'pannotator')
```
