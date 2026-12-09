### Loading and Editing the Username CSV

The username CSV supplies the user selector in the Annotation Panel. Use UTF-8 encoding and these two column headers:

- `user_name`: the name displayed in the selector.
- `value`: the user identifier stored in annotations and used in exported filenames.

For example:

```csv
user_name,value
Alex Example,Alex_Example
```

Use distinct, filename-safe identifiers in `value`; avoid spaces and characters such as `/`, `\\`, `:`, `*`, `?`, and `"`.

#### Loading or Editing the Table

1. Open **Settings > Main Settings > Annotation Panel Settings** and select the username CSV.
2. To edit the current file in place, choose **Edit Username Table**.
3. Click **Apply Changes** to refresh the user selector, then choose a user in the Annotation Panel.

Selecting a user loads the project's configured `annotationsFile`. This working annotations file is separate from the per-user filenames produced by **Export All Records**.

#### Project YAML Paths

`usernameLookupFile` can be a filename, a path relative to `projectFolder`, or an absolute path. A relative `projectFolder` is resolved from the YAML file's directory. Use `projectFolder: "."` when the username CSV is beside the YAML.

If users are missing from the selector, check the two column headers, file encoding, and configured path, then apply the changes again.
