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


## Building the WWII crew photos page

Browsers are dropping client-side XSLT, so the crew photos page is now built ahead of time:

- Edit `docs/saufley_crew_photos.xml` (schema: `docs/saufley_crew_photos.xsd`, layout: `docs/saufley_crew_photos.xsl`).
- The GitHub Action `.github/workflows/build-crew-photos.yml` validates the XML against the XSD with `xmllint`, transforms it with Saxon-HE, and commits the static `docs/saufley_crew_photos.html` back to `main`.
- To build locally (needs Java and `xmllint`): `bash src/build_crew_photos.sh`
