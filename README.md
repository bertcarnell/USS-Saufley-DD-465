# USS Saufley (DD-465)

Research surrounding the WWII service of the USS Saufley (DD-465) and her crew.

[Website](https://bertcarnell.github.io/USS-Saufley-DD-465/)

## Major Components

- XML Transcription of the War Reports from the National Archives
- Leaflet maps of the track of the USS Saufley baasse on the War Reports
- WWII Photographs of the Saufley Crew hosted on Amazon S3
- Saufley reunion photographs hosted on Amazon S3
- Other research about the ship and crew

## Contribute

If you have a photograph or information to contribute, please enter an [issue](https://github.com/bertcarnell/USS-Saufley-DD-465/issues).  As always, this is also an open source project, so pull requests are also encouraged.


## Building the XML pages

Browsers are dropping client-side XSLT, so the XML-driven pages are now built ahead of time into static HTML:

| Page | Data | Schema | Layout | Output |
|------|------|--------|--------|--------|
| WWII crew photos | `docs/saufley_crew_photos.xml` | `.xsd` | `.xsl` | `docs/saufley_crew_photos.html` |
| Reunion photos | `docs/saufley_reunion_photos.xml` | `.xsd` | `.xsl` | `docs/saufley_reunion_photos.html` |
| War Reports | `docs/USS_Saufley_WarReports.xml` | `.xsd` | `.xsl` | `docs/USS_Saufley_WarReports.html` |

- Edit the XML (and XSL for layout); do not edit the generated HTML.
- The GitHub Action `.github/workflows/build-xml-pages.yml` validates each XML file against its XSD with `xmllint`, transforms it with Saxon-HE using its XSL, and commits the static HTML back to `main`.
- To build locally (needs Java and `xmllint`): `bash src/build_xml_pages.sh` (or name specific pages, e.g. `bash src/build_xml_pages.sh saufley_crew_photos`).
