### Selecting a Lookup Help PDF

A help PDF explains the choices in a lookup table and how to score them. Include clear definitions, examples, and images where useful.

#### Selecting and Opening the PDF

1. Open **Settings > Lookups** and expand the required lookup.
2. Use its **Help File** selector to choose a valid PDF. The app copies the selected file into the current project.
3. In the Annotation Panel, click the button labelled with the lookup name followed by **Help**. For example, a lookup labelled `Condition` has a **Condition Help** button.

Help buttons are shown for enabled lookups. The PDF opens in a separate browser tab or window.

#### Project YAML Paths

Settings such as `lookup1HelpFile` accept paths relative to `projectFolder` or absolute paths, including PDFs outside the project folder. A relative `projectFolder` is resolved from the YAML file's directory. For a PDF beside the YAML, use `projectFolder: "."` and `lookup1HelpFile: help1.pdf`.

If the PDF does not open, check that the file exists, is readable, and is a valid PDF. Also check whether the browser blocked the new tab or window.
