# Harbor scenery

The catalog preview uses the same island, dock, weather station and boardwalk
as the interactive Ocean world. The race-start layer places the moored Boston
Whaler 190 under the committee helipad. Vehicle rigs, animated water and collision
shapes are separate. Rebuild the glTF from a locally served Ocean site after
changing the scenery. Set `OCEAN_URL` to its `sim/ocean.html` page.

```sh
node packages/sim/bake-bevy-ocean.mjs "$OCEAN_URL" \
  modelica/packs/RumPakStd/Worlds/Ocean/Resources/Visualization \
  "$(command -v chromium)" harbor race-start
```

The exporter groups surfaces by material and limits the harbor texture size to
512 pixels per side. The interactive renderer retains its original textures.
