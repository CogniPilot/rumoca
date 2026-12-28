# Import an MJCF or MJB robot

```bash
cargo run --locked -p rumoca-import-mjcf -- arm.xml Arm
```

A directory output creates a Modelica ECS package, example, metadata,
visual GLB, thumbnail and import report. See the
[robot import guide](../../docs/user-guide/src/simulation/importing-robots.md)
for strict mode, asset roots, Python, the supported MJB layout and validation.

## Data-only XML export

A `.mo` output selects the older XML exporter for existing package profiles.
The following restrictions apply to this path.

Run this from the repository root with a local MJCF file and an output package name.

```bash
cargo run --locked --manifest-path crates/rumoca-import-mjcf/Cargo.toml -- \
  arm.xml Arm.mo --visual-manifest arm.json
```

Use `Arm.Data()` wherever a `Rumoca.MultiBodyLie.FloatingTree` record is expected.
The root pose comes from the first keyframe or from the root body. Positions
are in metres, joint angles in radians and quaternions in scalar-first order.
The first six velocities describe the base. Independent hinges follow in
parent-first traversal order. Affine joint equalities share a coordinate and
intersect the limits on that coordinate.

### Supported inputs

Provide one free root with at least one hinged child. Give each body a unique
name, mass and principal inertias. Use quaternions for rotations, an explicit
radian compiler setting and named hinges at the body origin with zero reference.
Expand joint defaults, fixed links and robot includes first. By default the importer
reads only the supplied XML file. It does not run MuJoCo.

The optional JSON manifest records local mesh transforms and scales, body
indices, sensor mounts and contact spheres. Mesh files remain separate under
`meshes/`. Use relative file names without subdirectories. The importer carries
viscous damping and armature into the tree. Actuator control, friction laws,
other contact shapes, execution timing and terrain belong to the receiving
simulation. The generated tree alone does not reproduce a complete MJCF scene.

### Catalog preview

Pass `--preview Robot.glb --mesh-dir ./assets` to also build a self-contained
glTF file for both hosts. Only this option reads mesh data. Each visual mesh
must be a binary STL in the named directory. The importer keeps the local
transforms, scales and solid colors and computes the initial pose from the
first keyframe or the model defaults. It simplifies the visual triangles and
rebuilds normals offline. Collision and inertia data keep their original
precision. See the [G1 example](../../modelica/packs/RumPakStd/Entities/UnitreeG1/Resources/README.md).

### Package bindings

Use `--profile path/to/profile.json` to adapt the output to a Modelica package.
[The AgiBot example](../../modelica/packs/RumPakStd/Entities/AgibotA3Ultra/mjcf.json)
keeps robot-specific names and view offsets in the entity.

- `source` names the package containing a `Geometry` record derived from the
  floating tree. Each entry in `models` names a class accepting `rig=Data()`.
- `link_shells` selects a single explicit geometry per named body in the
  specified `class`. List bodies in `boxes` and `rounded_cylinders`. Each
  cylinder becomes an inscribed capsule with its original axis, radius and
  tip-to-tip length. The rounded end leaves space near the flat rim.
  The exporter rejects missing or ambiguous shapes, repeated owners, short
  cylinders and `fromto` placement. This opt-in binding requires a receiving
  geometry record with the fields in [Geometry.mo](../../modelica/packs/RumPakStd/Entities/AgibotA3Ultra/Geometry.mo).
- `contact_prefixes` and `contact_suffix` select collision spheres by name.
  Without filters the importer includes all spheres outside the visual class.
- `imu_sites` orders the selected sites. `optics` maps visual mesh names to
  pairs of sensor ID and kind. Only mounts present on the robot are emitted.
  The optional `lidar` ID sets `Geometry.lidarIndex` when the mount exists.
- `camera` identifies the mesh used for mounted views in `interaction`.
  `license` records the source license alongside the source digest.

Run `cargo test --locked --manifest-path crates/rumoca-import-mjcf/Cargo.toml` for
the self-contained arm and coupling examples. Keep licensed files local
according to the terms supplied with each model.
