# Rumoca content packs

The core library in `modelica/Rumoca` owns reusable interfaces, math, physics,
and examples such as the unit cube mesh. Content sources live here.

| Folder | Owns |
| --- | --- |
| `worlds/` | Terrain, roads, placed instances, scenes, and world definitions |
| `entities/` | Spawnable vehicles, actors, and their model and asset sources |
| `shared/` | Assets reused by packs. The shared audio catalog is in `shared/audio/`. |

World and entity folders are a catalog. A pack is a unit that can be built and
published. Put reusable building sets, vegetation kits, props, and materials in
their own shared packs when they have multiple consumers. Keep placement data
with the world and entity-specific audio with the entity.

The repository checkout keeps the existing `Rumoca.Worlds`,
`Rumoca.Systems` and resource paths through directory links. The assembler
creates conventional Modelica package directories for a portable installation.

```sh
node content/assemble-library.mjs /tmp/rumoca-core
node content/assemble-library.mjs /tmp/rumoca-with-content \
  content/entities/source-pack.json content/worlds/source-pack.json \
  content/worlds/coastal-drive/source-pack.json
```

An authored source pack lists its Modelica package directories in
`source-pack.json`. Package targets are relative to the assembled source root.
Optional resources can be listed in the same manifest. A pack can name the
source pack IDs it requires and can live outside this repository.

## Launch from an asset server

The [Coastal Drive pack](worlds/coastal-drive/README.md) exercises the browser
manifest. Stage a pack and serve its output over HTTP. At launch, pass the
address of its `pack.json` and select the world and entity.

```text
index.html?pack=https%3A%2F%2Fassets.example.org%2Fpines%2Fpack.json&world=pines&entity=rover
```

Repeat `pack=` to add more catalogs. Assets resolve relative to the manifest
that declares them. Tile paths resolve relative to the world's map. Unique
world and entity IDs let the launcher pair a world with the entity's compiled
runtime for that world. For a different host, enable CORS on the files it
serves. The same HTTP manifest can describe resources for a future native
loader.
