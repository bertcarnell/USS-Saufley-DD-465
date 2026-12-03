#!/usr/bin/env bash
# Copyright 2022 Robert Carnell
#
# Validate docs/saufley_crew_photos.xml against its XSD, then build the static
# page docs/saufley_crew_photos.html with Saxon-HE and the XSL stylesheet.
#
# Requirements: xmllint (libxml2-utils) and Java 11+.
# Saxon-HE is downloaded from Maven Central into .saxon/ if SAXON_JAR is not set.
#
# Usage (from the repository root):  bash src/build_crew_photos.sh
set -euo pipefail

SAXON_VERSION="${SAXON_VERSION:-12.5}"
XMLRESOLVER_VERSION="${XMLRESOLVER_VERSION:-5.2.2}"
DOCS="docs"
NAME="saufley_crew_photos"

cd "$(dirname "$0")/.."

echo "Validating ${DOCS}/${NAME}.xml against ${DOCS}/${NAME}.xsd"
xmllint --noout --schema "${DOCS}/${NAME}.xsd" "${DOCS}/${NAME}.xml"

if [ -z "${SAXON_JAR:-}" ]; then
  mkdir -p .saxon
  SAXON_JAR=".saxon/Saxon-HE-${SAXON_VERSION}.jar"
  RESOLVER_JAR=".saxon/xmlresolver-${XMLRESOLVER_VERSION}.jar"
  MAVEN="https://repo1.maven.org/maven2"
  [ -f "$SAXON_JAR" ] || curl -sSfL -o "$SAXON_JAR" \
    "${MAVEN}/net/sf/saxon/Saxon-HE/${SAXON_VERSION}/Saxon-HE-${SAXON_VERSION}.jar"
  [ -f "$RESOLVER_JAR" ] || curl -sSfL -o "$RESOLVER_JAR" \
    "${MAVEN}/org/xmlresolver/xmlresolver/${XMLRESOLVER_VERSION}/xmlresolver-${XMLRESOLVER_VERSION}.jar"
  CLASSPATH="${SAXON_JAR}:${RESOLVER_JAR}"
else
  CLASSPATH="${SAXON_JAR}"
fi

echo "Transforming with Saxon-HE ${SAXON_VERSION} -> ${DOCS}/${NAME}.html"
java -cp "$CLASSPATH" net.sf.saxon.Transform \
  -s:"${DOCS}/${NAME}.xml" \
  -xsl:"${DOCS}/${NAME}.xsl" \
  -o:"${DOCS}/${NAME}.html"

echo "Done."
