# Docs and Pages

## Site Layout

GitHub Pages serves one artifact assembled by the WASM build job in CI:

```text
https://cognipilot.github.io/rumoca/            ← playground (packages/playground)
https://cognipilot.github.io/rumoca/library/    ← Model Browser (packages/model-browser)
https://cognipilot.github.io/rumoca/user-guide/ ← mdBook, docs/user-guide
https://cognipilot.github.io/rumoca/dev-guide/  ← mdBook, docs/dev-guide
https://cognipilot.github.io/rumoca/pkg/<subdir>/ ← rumoca-bind-wasm package
https://cognipilot.github.io/rumoca/src/        ← playground JS modules
```

The WASM build job stages the Model Browser under `gh-pages/library/` and assembles
the playground and both books alongside it. Pull requests build the catalog.
Pushes to `main` publish the complete site. When a release tag is pushed with
the same commit, the tag run handles deployment. See [the CI workflow](https://github.com/CogniPilot/rumoca/blob/main/.github/workflows/ci.yml).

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

## Asset Site

GitHub Pages refuses a site over 1 GB. Files too heavy for it are served from a second host, described by
`packages/asset-site`: every file sits at an address that carries a digest of its bytes, is served with
`Access-Control-Allow-Origin: *` so that pages of the site may fetch it, and never changes. A push to `main`
deploys it (the `Deploy asset site` job, which needs the repository secret `CLOUDFLARE_API_TOKEN` and the
variable `CLOUDFLARE_ACCOUNT_ID`) and then fetches every file back as a page would. A pull request has no
token; `.github/scripts/asset-site.test.mjs` checks the built folder and the check itself against a local
host.

```bash
node packages/asset-site/build.mjs packages/asset-site/dist                 # the folder that is deployed
node packages/asset-site/check.mjs packages/asset-site/dist.manifest.json   # the deployed site, as a page fetches it
```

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
  requests through the lazy diffsol addon. Results render as an inline SVG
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
