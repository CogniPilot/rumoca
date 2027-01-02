# RumPakCities

RumPakCities contains detailed city worlds. The Indianapolis package contains
the surveyed terrain, road-deck contact data, driving scenario, and scenery
tiles for Downtown Indianapolis and Fountain Square.

Use Node.js from the repository root to stage the sources. The
[Standard Pack](../RumPakStd/README.md) supplies the Defender 110.
Create the parent directory first. Choose a fresh destination if
`target/cities-library` already exists.

```bash
mkdir -p target
node infra/modelica_models/assemble-library.mjs target/cities-library --builtin modelica/packs/RumPakCities/source-pack.json
```

Check for `Rumoca/`, `RumPakStd/` and `RumPakCities/` beneath
`target/cities-library/`. Add that parent directory to your Modelica tool's
library path and open
`RumPakCities.Worlds.Indianapolis.DefenderDrive`. The
[Cloudflare simulator](https://rumoca-site.jgoppert.workers.dev/sim/indianapolis.html)
loads the browser runtime and streams the scenery tiles.
