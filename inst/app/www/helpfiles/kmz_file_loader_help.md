### Loading a KMZ Image Collection

A KMZ is a compressed KML file that can contain images and geographic information. For panoramic annotation, use a KMZ containing equirectangular 360-degree JPEG images with the metadata needed to locate them on the map.

#### Before Loading

- Check **Settings > Main Settings > System Dependencies**. ExifTool is required to read image metadata; install it from this section if it is missing.
- Load the appropriate project YAML and lookup tables, then select a user in the Annotation Panel.

#### Loading the Images

1. In the Mapping Panel, use **Load A .kmz File** to select the collection.
2. Wait for extraction and metadata reading to finish. Large collections can take longer.
3. Select an image using the Image Panel selector or an image marker on the map.

Loading a project YAML reloads the app, so load the KMZ again afterward. Applying lookup or map/image display changes clears the current KMZ workspace; reload it to rebuild the annotation choices and map/image layers with those settings.

#### Troubleshooting

- **ExifTool Required**: install or check ExifTool in System Dependencies, then retry the KMZ.
- **Images missing or misplaced**: check that the KMZ contains supported JPEG images and suitable geographic metadata.
- **Panorama distorted**: check that the source image is an equirectangular panorama.

The default basemap is **Esri World Imagery** (`Esri.WorldImagery`); it does not require a Google Maps API key.
