# Legacy SLAM browser snapshots

The Rumoca library owns the current Modelica algorithms. The
`slam_web` application owns browser presentation and sensor transport.
The legacy exporter is available for consumers pinned to the old
`modelica_models` class layout.

## Generate a snapshot

Use a checkout of the legacy `modelica_models` repository. Choose a
committed revision that contains its SLAM source manifest and a fresh
output directory outside that checkout.

```sh
python infra/modelica_models/tools/slam/export_legacy_sources.py \
  --repository /path/to/modelica_models \
  --revision "$LEGACY_REVISION" \
  --output /path/to/new/slam-browser-snapshot
```

The exporter looks up `tools/slam/source-manifest.json` at the pinned
legacy revision. It emits the consumer's `models/...` paths and
`slam-provenance.json` with the resolved commit and source hashes.

## Update the consumer

1. Pin a published `modelica_models` commit and use its matching exporter.
2. Load the generated files and check class names, source paths and examples.
3. Run the consumer's runtime and browser tests before removing duplicate sources.
4. Retain the export provenance with the consumer's version information.

Edit algorithms in the canonical Modelica packages, then regenerate the
snapshot. Generated compatibility files are not a second source of truth.
