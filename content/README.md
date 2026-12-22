# Rumoca simulation content

The core library in [modelica/Rumoca](../modelica/Rumoca) owns reusable
interfaces, math, physics, and small examples. Simulation content lives here.

| Folder | Owns |
| --- | --- |
| [worlds](worlds/) | World definitions and their terrain, scenes, roads, and placements |
| [entities](entities/) | Vehicles, actors, and other models that can be placed in worlds |
| [shared](shared/) | Reusable assets, including [audio](shared/audio/) and [wreck meshes](shared/wrecks/) |
| [tests](tests/) | Modelica tests that require particular worlds or entities |

[City](worlds/Outdoor/City/), [Ocean](worlds/Outdoor/Ocean/), [Empty World](worlds/Utility/Empty/),
and [Coastal Drive](worlds/Outdoor/coastal-drive/) are worlds. A published asset pack
can contain any combination of worlds, entities, and shared assets. Put
reusable building sets, vegetation, props, or materials in `shared/` when
more than one world uses them. Each world owns the placement of those assets.

Both catalogs use the same folder structure. Put a model in
`worlds/<Category>/<World>/` or `entities/<Category>/<Entity>/`.
Auckland and IIHR are in `worlds/Labs/`. Defender is in
`entities/GroundVehicle/`. The category groups entries in the Model Browser.
Define a custom display name in the model folder's `model.json`. The
assembler preserves the Modelica class names declared by the packages.

## Assemble Modelica sources

The checkout has no links under `modelica/Rumoca` to simulation content.
Use the source folders above for authoring and the assembler for tools that
require a standard Modelica package tree. The assembled library uses
`Rumoca.Worlds` for worlds and `Rumoca.Entities` for authored entities.
The library's reusable ECS systems are collected in
[`Rumoca.Simulation.Systems`](../modelica/Rumoca/Simulation/Systems/).

```sh
node content/assemble-library.mjs /tmp/rumoca-core
node content/assemble-library.mjs /tmp/rumoca-library --builtin
node content/assemble-library.mjs /tmp/rumoca-coastal --builtin \
  content/worlds/Outdoor/coastal-drive/source-pack.json
```

Pass the assembled directory as the compiler's `--source-root`. The core
export contains the reusable library. The built-in assembly adds the worlds
and entities in the corresponding `package.order` files, shared resources,
and content tests under the assembled `Rumoca.Tests`. The vendor-independent
release archive uses this built-in assembly. Coastal Drive is an additional
world with its own source manifest.

A source manifest identifies its build inputs and their dependencies.
Package targets are relative to the assembled source root. The same manifest
can list resources. To select manifests individually, pass
`content/entities/source-pack.json`, `content/worlds/source-pack.json`, and
`content/shared/source-pack.json` as needed. A manifest can also live outside
this repository.

## Launch published content

Use Rumoca Sim's world and compatible entity picker. Empty World supplies
level ground and still air for the Defender 110 without any scenery.
[Coastal Drive's build](worlds/Outdoor/coastal-drive/README.md) shows how to stage a
world so the same picker can discover it.

The HTTP preview accepts additional published packs at launch. Serve the
build over HTTP and provide the address of its `pack.json` manifest. Select
the world and entity by ID.

```text
index.html?pack=https%3A%2F%2Fassets.example.org%2Fpines%2Fpack.json&world=pines&entity=rover
```

Repeat `pack=` to add more catalogs. Asset addresses resolve relative to the
manifest that declares them. Tile paths resolve relative to the world's map.
The launcher pairs a world with the entity's compiled runtime for that world.
Hosts serving assets across origins must enable CORS.
