# Import a floating-base robot

Run this from the repository root with a local MJCF file and an output package name.

```bash
cargo run --locked --manifest-path crates/rumoca-mjcf/Cargo.toml -- \
  arm.xml Arm.mo --visual-manifest arm.json
```

Use `Arm.Data()` wherever a `Rumoca.MultiBodyLie.FloatingTree` record is expected.
The root pose comes from the first keyframe or from the root body. Positions
are in metres, joint angles in radians and quaternions in scalar-first order.
The first six velocities describe the base. Independent hinges follow in
parent-first traversal order. Affine joint equalities share a coordinate and
intersect the limits on that coordinate.

## Supported inputs

Provide one free root with at least one hinged child. Give each body a unique
name, mass and principal inertias. Use quaternions for rotations, an explicit
radian compiler setting and named hinges at the body origin with zero reference.
Expand joint defaults, fixed links and robot includes first. The importer reads
the supplied XML file only. It does not resolve external files or run MuJoCo.

The optional JSON manifest records local mesh transforms and scales, body
indices, sensor mounts and contact spheres. Mesh files remain separate under
`meshes/`. Use relative file names without subdirectories. The importer carries
viscous damping and armature into the tree. Actuator control, friction laws,
other contact shapes, execution timing and terrain belong to the receiving
simulation. The generated tree alone does not reproduce a complete MJCF scene.

## Package bindings

Use `--profile path/to/profile.json` to adapt the output to a Modelica package.
[The AgiBot example](../../modelica/packs/RumPakStd/Entities/AgibotA3Ultra/mjcf.json)
keeps robot-specific names and view offsets in the entity.

- `source` names the package containing a `Geometry` record derived from the
  floating tree. Each entry in `models` names a class accepting `rig=Data()`.
- `contact_prefixes` and `contact_suffix` select collision spheres by name.
  Without filters the importer includes all spheres outside the visual class.
- `imu_sites` orders the selected sites. `optics` maps visual mesh names to
  pairs of sensor ID and kind. Only mounts present on the robot are emitted.
  The optional `lidar` ID sets `Geometry.lidarIndex` when the mount exists.
- `camera` identifies the mesh used for mounted views in `interaction`.
  `license` records the source license alongside the source digest.

Run `cargo test --locked --manifest-path crates/rumoca-mjcf/Cargo.toml` for
the self-contained arm and coupling examples. Keep licensed files local
according to the terms supplied with each model.
