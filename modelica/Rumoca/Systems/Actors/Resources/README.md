# Kinematic people

Use `Walker` for controllers that supply east and north velocity in metres per second. Each tick sweeps the footprint against world boxes and other bodies. Vertical placement comes from the world's terrain field or a supplied floor height. The gait advances with distance travelled. Start the walker on free ground.

Use `Rider` for passengers. Connect the parent's Rendered port to `mount`, set the seat offset in the hull frame, and vary `hike` from zero (seated) to one (extended). The parent supplies heave, roll and heading. The boat's own ballast model supplies the crew loads.

The skinned adult models in `Visualization/PersonMale.glb` and `Visualization/PersonFemale.glb` share the same animation names. Feed the entity's `rendered.pose` and `animation` state to `Preview/actor-visual.mjs`. The walk phase follows the distance accepted by collision response. At rest the actor shifts to the folded-arms idle. A seated actor follows its vehicle and blends between upright and extended hiking poses. The ten rigid link poses and the older `Person.glb` remain available for existing link-based viewers.

The figures and hairstyles come from [Quaternius Universal Base Characters](https://quaternius.com/packs/universalbasecharacters.html). The folded-arms idle and walking cycle come from [Universal Animation Library 2](https://quaternius.com/packs/universalanimationlibrary2.html). Both use the Standard CC0 downloads. The walk adapts the arms of `Walk_Carry_Loop` for empty hands. The seated and hiking poses are authored for Rumoca.

To reproduce the two GLBs, extract the two Standard archives into a common directory and run `python Source/build_person.py PATH_TO_EXTRACTED_PACKS` from this Resources directory with NumPy, SciPy and Pillow installed. The script retargets by bone name and bind frame, preserves the character's limb lengths, attaches hair to the head and packages textures into each GLB.

Runnable models include `Worlds.City.PedestrianWalk` and `Worlds.Ocean.Scenarios.KeeperWalk`, `HobieCrew` and `SeaRayPassenger` in the Rumoca library. The keeper example includes two floors, the stair flight, walls and furniture. Boat seat offsets are approximate.

To play the City example, compile `Rumoca.Worlds.City.PedestrianWalk` with the `fmi-ls-wasm` target and transpile the FMU with `packages/sim/build-runtime.mjs`. From the repository root, run `node packages/sim/stage-actor-preview.mjs PATH_TO_RUNTIME OUTPUT_DIRECTORY`, serve that directory over HTTP, and open `pedestrian.html`. WASD and the arrow keys move the walker. Use `pedestrian.html?character=female` for the second character.
