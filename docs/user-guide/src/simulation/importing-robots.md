# Import a robot into an ECS world

Start with a local MJCF XML, MuJoCo binary model (MJB), Gazebo SDFormat
(SDF) or HCDF description. The Rust importers create an ordinary Modelica
package. They require no running simulator, Python interpreter or MuJoCo
installation. Use the Python bindings if you prefer a notebook.

## Run a small example

From the repository root, enter `nix develop .#full`. Each command below
writes a **new** directory. Its last path component is the Modelica class name.
The commands refuse to replace an existing package.

```bash
cargo run --locked -p rumoca-import-hcdf -- \
  crates/rumoca-import-hcdf/tests/fixtures/linkage.hcdf FourBar --strict
cargo run --locked -p rumoca-import-mjcf -- \
  crates/rumoca-import-mjcf/tests/fixtures/arm.xml MjArm --strict
cargo run --locked -p rumoca-import-sdf -- \
  crates/rumoca-import-sdf/tests/fixtures/arm.sdf SdfArm --strict
```

Load the Modelica Standard Library, Rumoca and `FourBar/package.mo`.
Simulate `FourBar.Example` for the packaged world. To build your own
[world](ecs-worlds.md), use `FourBar.System` as the platform type.
The example follows the same pattern as other Rumoca robotics scenarios.

```modelica,fragment,context-robot-scenario
model MyTest
  extends Rumoca.Simulation.Robotics.Scenario(
    redeclare model PlatformType = FourBar.System);
end MyTest;
```

`Data` describes the MultiBodyLie tree. When inertial data are available,
`Plant` supplies the equations of motion and `System` wraps them as an ECS
entity with transforms, contact and the available drives and sensors.
If the source lacks usable inertias the importer can still emit a kinematic
entity for checking geometry. Supply masses and inertia tensors before
using that model for dynamics or training.

The linkage fixture is a planar parallelogram. It has a single independent
angle. The importer reduces the hinge relations when the geometry proves
them on the starting assembly branch. For a general supported loop,
MultiBodyLie enforces the remaining independent closure constraints during
the simulation. The constraints do not make every joint an independent
command. Check the closure residual under load when validating a new loop.

## Check the import

For an unfamiliar model, omit `--strict` on the first pass. Open
`import-report.json`. Each finding gives a severity (`level`), a stable
`code`, the affected `element`, a `message` and a suggested `repair` where
applicable. Address warnings and errors, then rerun with `--strict` to reject
either severity before writing files. Informational notes can describe
approximations. A clean report does not prove dynamic equivalence.

- Read `command_joints` before wiring a controller. These names give the
  command order. Check the generated drive equations for effort, position
  or velocity targets and limits.
- Read `sensor_channels` before wiring observations. `first` is the one-based
  start in `sensorData` and `width` is the number of scalars. Ideal inertial
  signals and camera poses still need the appropriate noise or rendering
  system for a particular experiment.
- Inspect `Resources/Visualization/preview.webp` and the articulated GLB
  beside it. Compare the rest pose, joint axes and scale with your source.
  The catalog entry is `model.json`. Visual meshes and physical collision
  geometry have separate roles.
- Review the source license and preserve required notices for the model
  and its assets when distributing an imported package.

Missing meshes, unsupported plugins and some invalid connections can produce
a partial package with findings. An unreadable file, an incompatible MJB
layout or a source with no recoverable links can fail immediately.

## Bring your own files

Keep local relative references beside the description. Repeat `--asset-root`
to allow additional search directories. For a URI such as
`model://mobile_arm/meshes/link.stl`, supply the directory containing
`mobile_arm`. Remote assets must be downloaded separately. Pass
`--within Lab.Robots` to make a package a child of `Lab.Robots` and add its
name to that parent's `package.order` if used.

For a physics-only MJB, supply visual MJCF separately. Match body names
and body frames. Each source resolves its meshes in its own directory.
The binary determines the dynamics, collision geometry and home pose.

```bash
cargo run --locked -p rumoca-import-mjcf -- \
  g1_train.mjb G1 --visual-source unitree_g1/g1_mjlab.xml --strict
```

The MJB reader targets the little-endian, double-precision MuJoCo 3.17.0
layout. Use source XML for other releases. On the pinned Unitree training
fixture, the generated `TrainingData` contains the constrained solver's
tables. The standalone `Example` uses the shared ECS plant. To check the
training equations use the RumPakStd UnitreeG1 training model.

## Use Python

The wheel exposes the same Rust importers as `rumoca.import_mjcf`,
`rumoca.import_hcdf` and `rumoca.import_sdf`. They accept paths, `name`,
`within`, `asset_roots` and `strict`. MJCF also accepts `visual_source`.

```python
from pathlib import Path
from tempfile import TemporaryDirectory
import rumoca

src = Path("crates/rumoca-import-mjcf/tests/fixtures/arm.xml")
pkg = rumoca.import_mjcf(src, name="Arm")
print(pkg.command_joints, pkg.sensor_channels)
for issue in pkg.findings:
    print(issue.level, issue.code, issue.element, issue.message, issue.repair)
if pkg.complete:
    with TemporaryDirectory() as tmp:
        entry = pkg.write(Path(tmp) / pkg.name)
        print(entry.read_text()[:160])
```

`pkg.source`, `pkg.glb` and `pkg.thumbnail` are available before writing.
Use `pkg.has_errors` to distinguish errors from a warnings-only import.
For a permanent package pass an unused directory to `pkg.write`.

## Validation scope

The importers focus on articulated hinge trees, fixed links and supported
closures. They convert selected controls into Modelica, including supported
Gazebo joint force and PID controllers. They never load a source plugin's
shared library. Check settings for friction, limits, solver parameters and
timing. Mesh collision uses convex hulls. Split concave parts into convex
pieces. Tessellated curved primitives, materials and ideal sensors can
differ from the source simulator.

With a built Rumoca CLI and an unpacked MSL root containing `Complex.mo`, run

```bash
cargo xtask verify robot-import "$RUMOCA_CLI" "$MSL_ROOT"
```

This simulates all three arm fixtures and drives the four-bar for one second.
Add `--g1-mjb "$MJB"` for the pinned G1 parameter comparison. Add
`--reference-python "$PYTHON"` with MuJoCo 3.17.0 and SDFormat 16.1.0
bindings for the MJCF arm's forward dynamics and the SDF arm's frame and
axis comparison. These optional checks use the external packages only as
references. Gazebo dynamics and complete robot training rollouts require
separate validation.
