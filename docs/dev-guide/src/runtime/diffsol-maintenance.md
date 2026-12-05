# Diffsol maintenance fork

Rumoca pins Diffsol 0.13.2 from the
[CogniPilot maintenance fork](https://github.com/CogniPilot/diffsol/tree/80ffcb582680128916e8e2deedb3ac8eacfe5e61)
as a direct git dependency in the root `[workspace.dependencies]`, inherited by
`rumoca-solver-diffsol`, and in the lockfile. The fork preserves every solver
source file from the former vendored dependency; solver behavior, API,
configured tolerances, and native/Wasm feature selection are unchanged.
Later solver corrections are fork commits recorded in its patch inventory.

The fork's [numerical patch inventory](https://github.com/CogniPilot/diffsol/blob/80ffcb582680128916e8e2deedb3ac8eacfe5e61/RUMOCA_PATCH.md)
records the original upstream revision, published-crate checksum, licensing,
numerical corrections, and existing regression tests. The
[maintenance guide](https://github.com/CogniPilot/diffsol/blob/80ffcb582680128916e8e2deedb3ac8eacfe5e61/RUMOCA_MAINTENANCE.md)
explains its version and validation scope. New dependency corrections belong
in the fork and require a new immutable revision in Cargo.toml and Cargo.lock.

The pin must stay a dependency, not a `[patch.crates-io]` entry. Cargo applies
a patch only to the workspace that declares it, so a crate that depends on
Rumoca through git resolved `diffsol = "0.13"` to the registry crate and ran
BDF without these corrections
([#717](https://github.com/CogniPilot/rumoca/issues/717)). Its accepted states
then disagreed with their own continuous extension, and a Model Exchange
session failed at its first sample with "accepted-interval right endpoint
sampler state ... disagreement exceeds" its tolerance. Check a consumer with
`cargo tree -i diffsol`; it must name the fork.

Publishing Rumoca crates to a registry still requires an upstream release
containing these fixes or an explicitly maintained published dependency,
because a registry crate cannot carry a git dependency. No full MSL/OMC
qualification or upstream-release claim follows from relocating identical
source.
