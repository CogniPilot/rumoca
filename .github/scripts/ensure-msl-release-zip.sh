#!/usr/bin/env bash
# Restore the MSL 4.1.0 release zip into target/msl, the layout the /sim
# runtimes and the library timing read. A cached copy is kept only in that
# exact layout.
set -euo pipefail
msl_dir=target/msl/ModelicaStandardLibrary-4.1.0
# Accept only the release-zip layout: a stale or foreign top-level entry
# (for example an unversioned Modelica/ tree) would load a second provider.
unexpected_entries=
for entry in "$msl_dir"/* "$msl_dir"/.[!.]*; do
  [[ -e "$entry" ]] || continue
  case "${entry##*/}" in
    Complex.mo | LICENSE | "Modelica 4.1.0" | "ModelicaReference 4.1.0" | "ModelicaServices 4.1.0" | ObsoleteModelica4.mo | README.md) ;;
    *) unexpected_entries+="${entry##*/} " ;;
  esac
done
if [[ -f "$msl_dir/Complex.mo" && -f "$msl_dir/Modelica 4.1.0/package.mo" && -z "$unexpected_entries" ]]; then
  echo "MSL cache is valid at $msl_dir"
  exit 0
fi
rm -rf "$msl_dir"
mkdir -p "$msl_dir"
curl --proto '=https' --tlsv1.2 --fail --location --silent --show-error \
  -o target/msl/msl-v4.1.0.zip \
  https://github.com/modelica/ModelicaStandardLibrary/releases/download/v4.1.0/ModelicaStandardLibrary_v4.1.0.zip
unzip -q target/msl/msl-v4.1.0.zip -d "$msl_dir"
rm target/msl/msl-v4.1.0.zip
test -f "$msl_dir/Complex.mo"
test -f "$msl_dir/Modelica 4.1.0/package.mo"
