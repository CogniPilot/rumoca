# Kinematic people

Use `Walker` for controllers that supply east and north velocity in metres per second. Each tick sweeps the footprint against world boxes and other bodies. Vertical placement comes from the world's terrain field or a supplied floor height. The gait advances with distance travelled. Start the walker on free ground.

Use `Rider` for passengers. Connect the parent's Rendered port to `mount`, set the seat offset in the hull frame, and vary `hike` from zero (seated) to one (extended). The parent supplies heave, roll and heading. The boat's own ballast model supplies the crew loads.

The ten nodes in `Visualization/Person.glb`, named `Link01` through `Link10`, take the world-space poses in `rendered.linkPose` in order. Modelica uses forward-left-up axes. A glTF viewer can apply the standard ENU-to-scene transform to each row. The source for the person mesh is in `Source/build_person.py`.

Runnable models include `Worlds.City.PedestrianWalk` and `Worlds.Ocean.Scenarios.KeeperWalk`, `HobieCrew` and `SeaRayPassenger` in the Rumoca library. The keeper example includes two floors, the stair flight, walls and furniture. Boat seat offsets are approximate.

To play the City example, compile `Rumoca.Worlds.City.PedestrianWalk` with the `fmi-ls-wasm` target and transpile the FMU with `packages/sim/build-runtime.mjs`. From the repository root, run `node packages/sim/stage-actor-preview.mjs PATH_TO_RUNTIME OUTPUT_DIRECTORY`, serve that directory over HTTP, and open `pedestrian.html`. WASD and the arrow keys move the walker.
