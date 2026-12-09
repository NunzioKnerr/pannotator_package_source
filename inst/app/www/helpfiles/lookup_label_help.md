### Setting a Lookup Label

The lookup label names an annotation field. It appears in the Annotation Panel, on the lookup's Help button, and as a column heading in exported annotation data.

Choose a clear, descriptive label, such as `Species`, `Condition`, or `Crown dieback score`. Spaces are allowed. If downstream scripts expect simple column names, use a consistent style such as `crown_dieback_score`.

#### Changing the Label

1. Open **Settings > Lookups** and expand the required lookup.
2. Enter the label in **Lookup N Label**.
3. Click **Apply Changes**. Applying lookup changes clears the current KMZ workspace; load the KMZ again to continue.

Changing a label changes the exported column heading. Keep labels stable when combining exports or using scripts that depend on those headings. The CSV's `value` column controls the stored annotation values independently of the label.
