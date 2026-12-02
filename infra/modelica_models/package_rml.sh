#!/usr/bin/env bash
# Package the libraries in modelica/ as the release zip rml-<version>.zip,
# whose one directory rml-<version>/ is the committed modelica/.
#
#   infra/modelica_models/package_rml.sh <version> <output-dir>
set -euo pipefail
version=${1:?version}
out=$(realpath "${2:?output directory}")
cd "$(dirname "$0")/../.."
git archive --format=zip --prefix="rml-$version/" -o "$out/rml-$version.zip" HEAD:modelica
