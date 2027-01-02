# Installation

For the [Quick Start](./quickstart.md) install the command-line program
`rumoca`. The ball and [coffee](./first-model.md) examples run without
external libraries. If you only want to edit an equation and see its
solution, open the [Playground](https://cognipilot.github.io/rumoca/).

## Prebuilt Binaries (Recommended)

Choose a binary for your operating system and processor from
[GitHub Releases](https://github.com/CogniPilot/rumoca/releases), or
review the [installer](https://github.com/CogniPilot/rumoca/blob/main/infra/install/install.sh)
before using this shortcut on Linux or macOS.

```bash
curl --proto '=https' --tlsv1.2 -LsSf https://raw.githubusercontent.com/cognipilot/rumoca/main/infra/install/install.sh | bash
```

To reproduce an older environment, substitute its release tag in the
following example. The additional `--with-lsp` installs the language
server. The example tag is historical and may lack newer commands.

```bash
curl --proto '=https' --tlsv1.2 -LsSf https://raw.githubusercontent.com/cognipilot/rumoca/main/infra/install/install.sh | bash -s -- --version v0.8.0 --with-lsp
```

Windows users can use the [PowerShell installer](https://github.com/CogniPilot/rumoca/blob/main/infra/install/install.ps1).

The shell installer uses `~/.local/bin` unless you set `--bin-dir`.
Add that directory to your shell's `PATH` if necessary, then check
which version your terminal finds.

```bash
rumoca --version
```

Look for `rumoca` followed by a version. Record that version and, if
available, the output of `rumoca build-info`. A release binary can differ
from a source checkout. Check `rumoca sim --help` before using a flag
from a newer guide. You can now [simulate the ball](./quickstart.md).

## VS Code Extension

Install **Rumoca Modelica** from the
[VS Code marketplace](https://marketplace.visualstudio.com/items?itemName=JamesGoppert.rumoca-modelica).
The extension bundles its own `rumoca-lsp` server, so it works without a
separate compiler install. See [VS Code Extension](../tools/vscode.md).

## Python Package

For Python, use a virtual environment with Python 3.10 or later. The
command below installs the core package. The [Python walkthrough](../tools/python.md)
lists the extras needed for plots and data frames.

```bash
pip install rumoca
```

Check the CLI separately with `rumoca --version` before following shell examples.

## Shell Completions

Create the destination directory first with
`mkdir -p ~/.local/share/bash-completion/completions`.

```bash
rumoca completions bash > ~/.local/share/bash-completion/completions/rumoca
```

Run `rumoca completions --help` for the list of supported shells.

## From Source

Install the Rust toolchain selected by `rust-toolchain.toml`, then build the
workspace:

```bash
git clone https://github.com/CogniPilot/rumoca
cd rumoca
cargo build --workspace
```

From the checkout root, use `./target/debug/rumoca --version` to check
the local build. Building the workspace does not add `rumoca` to your
shell's path. For a release build of just the CLI, try the following.

```bash
cargo run -p rumoca --release -- --help
```

The repository includes an `xtask` developer CLI used by CI and local
development (`cargo xtask verify quick`, `cargo xtask vscode test`, …). It is
documented in the
[Rumoca Dev Guide](https://cognipilot.github.io/rumoca/dev-guide/) book and
`CONTRIBUTING.md`.

## Modelica Library Dependencies

Some repository examples use pinned Modelica dependencies declared in
`examples/modelica_dependencies.toml`. Fetch them with:

```bash
cargo xtask repo modelica-deps ensure
```

The repository records library locations in `examples/rumoca-workspace.toml`
relative to that file. The command can download dependencies into
`target/`. A direct CLI run may still need `--source-root`. See
[Using Modelica Libraries](../language/libraries.md) for package lookup.
