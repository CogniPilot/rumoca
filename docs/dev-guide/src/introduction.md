<p align="center">
  <img
    src="./assets/rumoca-dev-guide.png"
    alt="Rumoca Dev Guide cover"
    style="max-width: min(100%, 300px); height: auto;"
  />
</p>

Follow [one model through the compiler](./compiler/pipeline-overview.md)
from Modelica source to equations and generated code. To try a simulation
first, start with the [user guide](https://cognipilot.github.io/rumoca/user-guide/).
To change the compiler, follow the [build instructions](./contributing/setup.md).

Rumoca is written in Rust. Its front end turns models into
differential-algebraic equations (DAEs). Downstream stages prepare equations
for numerical solvers and generate code for specific targets. The CLI,
language server and browser share compiler code. The available solvers and
exports depend on the build.

## How to Use This Book

- **New to the codebase?** Read the *How the Compiler Works* part in order
  — it follows a model from source text to simulation results.
- **Fixing a bug or adding a feature?** Start with
  [Getting Started](./contributing/setup.md), then read the chapter for the
  pipeline stage you are touching, then read the spec that owns it.
- **Looking up a rule?** Skip this book and go straight to
  [`spec/`](https://github.com/CogniPilot/rumoca/tree/main/spec).

## Design rules and proposals

Normative architecture and contribution rules live in
[`spec/`](https://github.com/CogniPilot/rumoca/tree/main/spec), and
[`AGENTS.md`](https://github.com/CogniPilot/rumoca/blob/main/AGENTS.md) is
the routing index from task to spec. Check each document's status before
treating a design as implemented. See [how to read a spec](./contributing/specs-process.md).

## Philosophy in One Paragraph

Rumoca's core scope ends at DAE generation
([SPEC_0031](https://github.com/CogniPilot/rumoca/blob/main/spec/SPEC_0031_COMPILER_PHILOSOPHY.md)):
the compiler builds a stable, deterministic, solver-agnostic DAE, and
everything downstream — solvers, runtimes, viewers, bindings, code
generation targets — is a replaceable extension layered on that contract.
Most architectural decisions in the codebase trace back to defending that
boundary.

## Prerequisites

You should be comfortable with Rust, basic compiler concepts (parsing, ASTs,
type checking), and Git/GitHub workflows. Familiarity with Modelica helps
but is not required — the [user guide](https://cognipilot.github.io/rumoca/user-guide/)
and the chapters here explain the concepts where they matter.
