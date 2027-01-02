# Docs and Pages

## Site Layout

The WASM build job assembles these paths in one GitHub Pages artifact.

```text
https://cognipilot.github.io/rumoca/            ← playground (packages/playground)
https://cognipilot.github.io/rumoca/library/    ← Model Browser (packages/model-browser)
https://cognipilot.github.io/rumoca/library-report/ ← Buildings parity report
https://cognipilot.github.io/rumoca/user-guide/ ← mdBook, docs/user-guide
https://cognipilot.github.io/rumoca/dev-guide/  ← mdBook, docs/dev-guide
https://cognipilot.github.io/rumoca/pkg/<subdir>/ ← rumoca-bind-wasm package
https://cognipilot.github.io/rumoca/src/        ← playground JS modules
```

The WASM build stages the Model Browser under `gh-pages/library/` alongside
the playground and both books. Pull requests build the catalog. A successful
site build on the current `main` can deploy Pages. A release has
[additional checks](https://github.com/CogniPilot/rumoca/blob/main/.github/workflows/ci.yml).

## Release evidence

For a new version, the pushed tag must identify the exact source being
qualified. The workflow checks required job results and verifies the bundle
inventory, product versions, source identity, proof summary and coverage
measurement. Deployment checks the qualified files again. A successful
PR build alone cannot qualify a release.

Historical recovery uses a separate path on `main` for the pinned
`v0.10.3` and `v0.12.0` sources only. The dashboard comes from the
workflow revision. Recovery checks bind both revisions to the run and
artifact digests. A local check of that policy does not establish that
every historical build or deployment dependency is still available.

To exercise the policy locally, run these tests from the repository root
with Node.js, Python 3.11 or later, Git and the Rust toolchain available.

```bash
node --test .github/scripts/release-recovery.test.mjs
python3 .github/scripts/release_qualification_test.py -v
```

The tests use local fixtures. See [compiler assurance](../architecture/assurance-evidence.md)
for the scope of bounded verification.

## Nightly Buildings report

The Pages build copies `packages/library-report` and includes an available
snapshot of `results.json` from the `library-reports` branch. The dashboard
checks that branch for the latest nightly data when opened online. It shows
the bundled snapshot if the request fails, with the date and revision of
the results on display. Publishing the data branch leaves the guides and
playground in place.

To check the dashboard locally, run `cargo xtask verify library-survey run`.
Open `target/library-survey/Buildings_latest/report/index.html` to see the
results for your checkout. The downloaded `library-report` workflow artifact
also works offline.

## Modelica library reference

Edit `Documentation(info=...)` on the Modelica class for package help,
parameter semantics and examples. The **Modelica reference** in the
Model Browser reads these annotations with Rumoca's parser. Use
`modelica://Rumoca.Package.Class` links to connect classes in the browser
and in Modelica tools.

After building the native compiler, generate the same reference used by
Pages with `node packages/model-browser/build.mjs target/model-browser`.
The reference lists the checkout's `HEAD` as `main`; `--main-ref <ref>`
names another commit, as Pages does with the fetched `main` on a push.
Serve the generated directory over HTTP and open `reference.html`.
A class can be linked directly with `reference.html?class=Rumoca.ReinforcementLearning`.

## Cloudflare site

[Cloudflare](https://rumoca-site.jgoppert.workers.dev/) and
[GitHub Pages](https://cognipilot.github.io/rumoca/) both serve the playground,
simulator, Model Browser, and the user and developer guides. Open the GitHub
Pages URL directly if Cloudflare is unavailable.

GitHub Pages carries `RumPakStd`. The build stages the Indianapolis runtime,
scenery and catalog entries from `RumPakCities` separately. The Cloudflare
job combines those files with the GitHub Pages artifact, checks the
Cloudflare Free plan asset limits, and adds index routing for directory URLs.
Cloudflare serves the complete site through Workers Static Assets.

Each host publishes one current site. Git tags keep the source revision, and
Cloudflare's deployment history supports recent rollbacks.

The deployment job uses the `CLOUDFLARE_API_TOKEN` repository secret and the
`CLOUDFLARE_ACCOUNT_ID` variable. After the upload, it opens the simulator's
worlds in Chromium and Firefox using the Cloudflare URL.

## Books

Both books are mdBook projects (`docs/user-guide`, `docs/dev-guide`).

```bash
cargo xtask docs build       # build both books
cargo xtask docs serve       # build and host both books locally
cargo xtask verify docs        # the docs CI gate
```

## Repository Web Layout

| Location | Role |
|---|---|
| `packages/rumoca` | npm/WASM package entrypoint. Its build writes generated `dist/<profile>-<variant>` packages; checked-in sources stay small. |
| `packages/rumoca-web` | Single source for hand-written browser runtime and visualization JavaScript/CSS, plus npm-managed browser dependencies. |
| `crates/rumoca-web` | Rust crate that embeds the web package for native reports/viewer shells; `crates/rumoca-web/web` points at `packages/rumoca-web` so Cargo packaging and npm packaging use the same sources. |
| `packages/playground` | Static playground app and browser smoke tests; it is a product package, not a reusable JavaScript library. |
| `packages/vscode` | VS Code extension, including offline webview assets built from the same `packages/rumoca-web` source package. |
| `docs/user-guide/live` | mdBook live-example harness. `docs/dev-guide/live` is a symlink to it. |
| `infra/` | Installer, Nix, and runtime dependency integration; not npm/Cargo package source. |

Do not check generated/minified vendor JavaScript into the tree. Browser
dependencies are normal npm dependencies and are staged into ignored/generated
outputs by package-local builds or `cargo xtask` commands.

## Live Examples

Fenced blocks annotated `modelica,interactive` become editable, runnable
mini editors backed by the WASM package. The harness is
`docs/user-guide/live/rumoca-live.js` (+ `.css`), wired into both books via
`additional-js`/`additional-css` in their `book.toml`s —
`docs/dev-guide/live` is a symlink to the user-guide copy so there is a
single source.

How it works:

- **Editors** are Monaco from staged local vendor assets, using the shared
  Modelica language definition
  `packages/rumoca-web/runtime/modelica_language.js`, with a plain-textarea
  fallback when those assets are absent.
- **Read-only listings** use the same Monaco tokenizer as the runnable examples.
  They mount near the viewport and keep the full source available for copying and printing.
- **Language services** run in a worker. Browsers with module shared workers
  can reuse parsed libraries for completion, hover, and parameter discovery across chapters.
- **Execution controls** are opt-in per fence. Use `gpu` to select GPU by
  default, `gpu-optional` to offer it unchecked, and `live-inputs` for a model
  with working live inputs. These controls appear after the browser finds a
  WebGPU adapter. Simulation and code-generation examples share the Settings panel.
- **Simulate** calls the shared `packages/rumoca-web/runtime/rumoca_runtime.js`
  interface, which loads the parsed source-root cache and routes explicit BDF
  requests through the lazy BDF addon. Results render as an inline SVG
  plot. **Show DAE** uses the same runtime to render the `dae-modelica`
  target.
- **Scenario blocks** can point at a staged `rumoca-scenario.toml` with
  `// rumoca-live-scenario: ...`. The book build copies repository examples
  into `repo-examples/` and writes a visible `rumoca-workspace.toml` for the
  staged examples. When the pinned MSL/CMM libraries are present under
  `target/`, it writes a parsed source-root cache plus manifest so browser runs
  honor the effective workspace roots without loading raw library source files
  at runtime.
- **Package discovery** probes `<site>/pkg/<subdir>/` (deployed layout)
  and `<repo>/packages/rumoca/dist/<subdir>/` (local repo-root serve), overridable with
  `window.RUMOCA_LIVE_PKG_BASE`. The runnable chapter loads WASM alongside Monaco before the first
  run. `cargo xtask docs serve` builds the missing local package
  before serving unless `--skip-wasm-build` is passed.
- **Visualizations**: a `viz-radial` fence annotation adds a built-in
  animated cross-section for 1-D array states; a following
  `js,rumoca-viz` fence becomes an *editable* visualization script that
  receives `{ payload, times, names, data, container, api }` (see the
  turkey and 2-D wave pages in the user guide for worked examples).

Authoring a live example:

````markdown
```modelica,interactive
model M ... end M;
```
````

Keep embedded models validated — simulate them with the native CLI before
committing, and give them an `experiment` annotation so browser runs have
sensible defaults.

Local testing with the WASM parts active: run `cargo xtask docs serve` and
open the printed guide URL. A manual browser smoke test
covering the live widgets lives at
`packages/playground/tests/book_live_smoke.mjs`.

## Updating the Pages Artifact

`cargo xtask docs build` runs inside the WASM CI job for both books after
`cargo xtask repo modelica-deps ensure`; broken book builds therefore block
the Pages deployment rather than shipping. The symlinked `live/` assets are
copied into each book's output with hashed filenames automatically.
