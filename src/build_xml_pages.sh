#!/usr/bin/env bash
# Copyright 2022 Robert Carnell
#
# For each XML page in docs/, validate <name>.xml against <name>.xsd, then
# build the static page <name>.html with Saxon-HE and <name>.xsl.
#
# Requirements: xmllint (libxml2-utils) and Java 11+.
# Saxon-HE is downloaded from Maven Central into .saxon/ if SAXON_JAR is not set.
#
# Usage (from anywhere in the repository):
#   bash src/build_xml_pages.sh                 # build all pages
#   bash src/build_xml_pages.sh saufley_crew_photos   # build only the named page(s)
set -euo pipefail

SAXON_VERSION="${SAXON_VERSION:-12.5}"
XMLRESOLVER_VERSION="${XMLRESOLVER_VERSION:-5.2.2}"
DOCS="docs"
# Pages built by this script (each needs <name>.xml, <name>.xsd and <name>.xsl in docs/)
ALL_PAGES=(
  saufley_crew_photos
  saufley_reunion_photos
  USS_Saufley_WarReports
)

cd "$(dirname "$0")/.."

if [ "$#" -gt 0 ]; then
  PAGES=("$@")
else
  PAGES=("${ALL_PAGES[@]}")
fi

# Validate everything first so no page is rebuilt from invalid XML
for NAME in "${PAGES[@]}"; do
  echo "Validating ${DOCS}/${NAME}.xml against ${DOCS}/${NAME}.xsd"
  xmllint --noout --schema "${DOCS}/${NAME}.xsd" "${DOCS}/${NAME}.xml"
done

if [ -z "${SAXON_JAR:-}" ]; then
  mkdir -p .saxon
  SAXON_JAR=".saxon/Saxon-HE-${SAXON_VERSION}.jar"
  RESOLVER_JAR=".saxon/xmlresolver-${XMLRESOLVER_VERSION}.jar"
  MAVEN="https://repo1.maven.org/maven2"
  [ -f "$SAXON_JAR" ] || curl -sSfL --retry 4 -o "$SAXON_JAR" \
    "${MAVEN}/net/sf/saxon/Saxon-HE/${SAXON_VERSION}/Saxon-HE-${SAXON_VERSION}.jar"
  [ -f "$RESOLVER_JAR" ] || curl -sSfL --retry 4 -o "$RESOLVER_JAR" \
    "${MAVEN}/org/xmlresolver/xmlresolver/${XMLRESOLVER_VERSION}/xmlresolver-${XMLRESOLVER_VERSION}.jar"
  CLASSPATH="${SAXON_JAR}:${RESOLVER_JAR}"
else
  CLASSPATH="${SAXON_JAR}"
fi

for NAME in "${PAGES[@]}"; do
  echo "Transforming with Saxon-HE ${SAXON_VERSION} -> ${DOCS}/${NAME}.html"
  java -cp "$CLASSPATH" net.sf.saxon.Transform \
    -s:"${DOCS}/${NAME}.xml" \
    -xsl:"${DOCS}/${NAME}.xsl" \
    -o:"${DOCS}/${NAME}.html"
done

echo "Done."
