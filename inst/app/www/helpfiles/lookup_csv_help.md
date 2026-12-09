### Loading and Editing an Annotation Lookup CSV

A lookup CSV supplies the choices for an annotation field. Use UTF-8 encoding and these two column headers:

- `display`: the text shown in the dropdown menu.
- `value`: the value stored in annotation records.

For example:

```csv
display,value
Healthy,healthy
Damaged,damaged
```

#### Loading or Editing the Table

1. Open **Settings > Lookups** and expand the required lookup.
2. Select its CSV file, or choose **Edit Lookup N Table** to open the current table for editing in place.
3. Review the notice above the settings tabs. Table edits are saved to the configured CSV file.
4. Click **Apply Changes** to refresh annotation choices. Applying lookup changes clears the current KMZ workspace; load the KMZ again to continue.

Lookup 1 is always available. Lookups 2 to 4 can be enabled as needed. The app checks the currently loaded annotations before accepting a replacement table or disabling a lookup. A change that removes values used by those annotations is blocked; retain the used values or review the annotations first.

#### Project YAML Paths

Settings such as `lookup1CsvFile` can contain a filename, a path relative to `projectFolder`, or an absolute path. A relative `projectFolder` is resolved from the YAML file's directory. For files beside the YAML, use `projectFolder: "."` and `lookup1CsvFile: lookup1.csv`.

If choices do not appear after applying changes and reloading the KMZ, check the CSV headers, encoding, and configured file path.
