# Rumoca Standard Pack

Browse the classes and their documentation in the [Modelica reference](https://cognipilot.github.io/rumoca/library/reference.html?class=RumPakStd).

`RumPakStd` is a top-level Modelica package with authored worlds,
entities, and shared resources. It uses the [Rumoca library](../../Rumoca/README.md)
for reusable systems, interfaces, and mathematics. The official pack
namespace convention is `RumPak` followed by a distinct short name,
as in `RumPakStd` and `RumPakLabs`. A third-party pack can use its own
distinct Modelica package name.

| Folder | Owns |
| --- | --- |
| [Worlds](Worlds/) | World definitions, terrain, roads, and scene placement |
| [Entities](Entities/) | Vehicles, characters, sensors, and their world adapters |
| [Systems](Systems/) | Reusable behavior shared by standard worlds or entities |
| [Resources](Resources/) | Shared assets such as [audio](Resources/Audio/) and [wreck meshes](Resources/Wrecks/) |
| [Tests](Tests/) | Tests that exercise the pack |

The package and its subpackages use Modelica's directory mapping. Place a
world in `Worlds/<World>/` and an entity in `Entities/<Entity>/`.
Use a unique Modelica name within each package and add new classes to its
`package.order`. Store display names and browsing tags in `model.json`.
For a standalone system model, put the tags in a JSON file beside it with
the same basename. Use `World` and `Entity` to describe supported scopes.
Write class documentation with `annotation(Documentation(info=...))` so it
appears in the same Modelica reference as the core library.
[Modelica package directory mapping](https://specification.modelica.org/maint/3.6/packages.html#directory-hierarchy-mapping).

## Install

Choose the core library archive for reusable models such as `Rumoca.FFT`.
Choose the Standard Pack archive to get the pack and its matching core in
one download. It extracts `Rumoca/` and `RumPakStd/` next to each
other. Add their parent directory and the Modelica Standard Library to
`MODELICAPATH`. Release builds stamp both packages from the same release
version. The pack declares that exact dependency through `uses(Rumoca(...))`.
In tools that open package files directly, open `Rumoca/package.mo` first
and then `RumPakStd/package.mo`.

## Build from the checkout

Run either assembly command from the repository root with Node.js. Each
destination must be new and its parent must exist. The first Node command stages
the core without its test package. The second stages both packages and their tests.

```sh
mkdir -p target
node infra/modelica_models/assemble-library.mjs target/rumoca-core
node infra/modelica_models/assemble-library.mjs target/rumoca-library --builtin
```

For the standard pack, check for `Rumoca/package.mo` and
`RumPakStd/package.mo` under `target/rumoca-library/`. Pass
`--source-root target/rumoca-library` to the compiler. `--builtin` stages
`RumPakStd`, including [Coastal Drive](Worlds/CoastalDrive/README.md).
Tools that open packages directly can load both `package.mo` files.

To stage an additional pack, pass its `source-pack.json` path. The manifest
identifies the Modelica package in the same directory, its ID, and any
required packs. Each pack has a distinct Modelica root. The assembler
checks namespace collisions and rejects a declared `requiresRumoca` version
that differs from the current library version.

## Launch published assets

The HTTP preview can launch a world and a compatible entity using a published
`pack.json` address. See [Coastal Drive's build](Worlds/CoastalDrive/README.md)
for an example.

```text
index.html?pack=https%3A%2F%2Fassets.example.org%2Fpines%2Fpack.json&world=pines&entity=rover
```

Repeat `pack=` to add catalogs. Asset addresses resolve relative to the
manifest that declares them. Tile paths resolve relative to the world's map.
Hosts serving assets across origins must enable CORS.
