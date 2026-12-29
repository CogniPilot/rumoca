# RumPakCities

RumPakCities contains detailed city worlds. The Indianapolis package contains
the surveyed terrain, road-deck contact data, driving scenario, and scenery
tiles for Downtown Indianapolis and Fountain Square.

To stage the source packages for local compilation, run this from the
repository root. The standard pack supplies the Defender 110.

```bash
node infra/modelica_models/assemble-library.mjs target/cities-library --builtin modelica/packs/RumPakCities/source-pack.json
```

Set your Modelica tool's library path to the assembled directory and open
`RumPakCities.Worlds.Indianapolis.DefenderDrive`. The
[Cloudflare simulator](https://rumoca-site.jgoppert.workers.dev/sim/indianapolis.html)
loads the browser runtime and streams the scenery tiles.
