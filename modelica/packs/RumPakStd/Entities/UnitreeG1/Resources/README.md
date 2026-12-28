# Unitree G1 preview

The catalog uses the 35 visual meshes from [Unitree G1 in MuJoCo Menagerie](https://github.com/google-deepmind/mujoco_menagerie/tree/0b8773ab17a2472e819ac366cd9f73d4df352435/unitree_g1) under the [BSD 3-Clause license](LICENSE).
The importer reduces 393,270 triangles to 36,567 and keeps each visual on its
body in the home pose. The preview and its thumbnail have no effect on the
inertia, actuation or contacts of the [training model](../README.md).

For a new full-resolution ECS package, set `MJB` to the pinned training
fixture and `G1` to the Menagerie directory with its `assets/`. Run

```bash
cargo run --locked -p rumoca-import-mjcf -- "$MJB" FullG1 \
  --visual-source "$G1/g1_mjlab.xml" --strict
```

The binary supplies the home pose. No edit to the MJCF is required.

To reproduce the smaller catalog preview, copy `g1_mjlab.xml` and its `assets/` directory
from that revision. Save a copy as `home.xml` and insert the keyframe from
the training model before the closing `</mujoco>` tag.

```xml
<keyframe>
  <key name="home" qpos="0 0 0.783675 1 0 0 0 -0.1 0 0 0.3 -0.2 0 -0.1 0 0 0.3 -0.2 0 0 0 0 0.2 0.2 0 1.28 0 0 0 0.2 -0.2 0 1.28 0 0 0"/>
</keyframe>
```

From the repository root, with `G1` set to the directory containing the copy,
run the offline importer. Only copy the resulting `UnitreeG1.glb` to
`Resources/Visualization/`. The generated tree is a separate model.

```sh
cargo run --locked --manifest-path crates/rumoca-import-mjcf/Cargo.toml -- \
  "$G1/home.xml" "$G1/Robot.mo" --mesh-dir "$G1/assets" --preview "$G1/UnitreeG1.glb"
```
