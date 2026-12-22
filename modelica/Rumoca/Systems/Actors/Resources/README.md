# Kinematic people

Use `Walker` for controllers that supply east and north velocity in metres per second. Each tick sweeps the footprint against world boxes and other bodies. Vertical placement comes from the world's terrain field or a supplied floor height. The gait advances with distance travelled. Start the walker on free ground.

Use `Rider` for passengers. Connect the parent's Rendered port to `mount`, set the seat offset in the hull frame, and vary `hike` from zero (seated) to one (extended). The parent supplies heave, roll and heading. The boat's own ballast model supplies the crew loads.

The skinned adult models in `Visualization/PersonMale.glb` and `Visualization/PersonFemale.glb` share the same animation names. Feed the entity's `rendered.pose` and `animation` state to `Preview/actor-visual.mjs`. The walk phase follows the distance accepted by collision response. At rest the actor shifts to the folded-arms idle. A seated actor follows its vehicle and blends between upright and extended hiking poses. The ten rigid link poses and the older `Person.glb` remain available for existing link-based viewers.

Both bodies wear contemporary clothes. Outfit 1 pairs a short-sleeve T-shirt with jeans. Outfit 2 pairs a crewneck sweatshirt with chinos. Each has low-top sneakers. `Appearance` controls body, outfit, shirt color and hair. A zero choice lets Modelica select that field from the seed. The same seed gives a Walker and Rider the same appearance. For example,

```modelica
Rumoca.Systems.Actors.Walker keeper(appearance(seed=88, outfit=2));
Rumoca.Systems.Actors.Rider passenger(appearance(seed=88, outfit=2));
```

The bodies and hair come from [Universal Base Characters](https://quaternius.com/packs/universalbasecharacters.html), the ordinary walk from [Universal Animation Library](https://quaternius.com/packs/universalanimationlibrary.html), and the folded-arms idle from [Universal Animation Library 2](https://quaternius.com/packs/universalanimationlibrary2.html). All three Standard packs are CC0. The outfits, sneakers and vehicle poses were authored for Rumoca.

To rebuild the four GLBs, extract the three Standard packs into one directory. Run `node Source/build-person.mjs PATH_TO_EXTRACTED_PACKS` from this Resources directory with FFmpeg on the path. The builder fits the garments in bind pose and retargets the clips by bone name.

Runnable models include `Worlds.City.PedestrianWalk` and `Worlds.Ocean.Scenarios.KeeperWalk`, `HobieCrew` and `SeaRayPassenger` in the Rumoca library. The keeper example includes two floors, the stair flight, walls and furniture. Boat seat offsets are approximate.

To play the City example, compile `Rumoca.Worlds.City.PedestrianWalk` with the `fmi-ls-wasm` target and transpile the FMU with `packages/sim/build-runtime.mjs`. From the repository root, run `node packages/sim/stage-actor-preview.mjs PATH_TO_RUNTIME OUTPUT_DIRECTORY`, serve that directory over HTTP, and open `pedestrian.html`. Choose **Spawn actor** to configure a person and copy the displayed Modelica declaration. The selector switches between spawned people. WASD and the arrow keys move relative to the camera. Drag to look around. V switches between third person and eye height. Clicking the scene in first person captures the mouse, and Escape releases it. Use `pedestrian.html?character=female` for the second character.
