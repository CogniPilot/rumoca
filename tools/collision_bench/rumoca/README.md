# Rumoca collision benchmark

This adapter compiles the checkout's `Collision.sphereSphere` and `Collision.sphereBox` functions with Rumoca. It uses the same scalar-returning Modelica wrappers and benchmark driver as the OpenModelica adapter. A native executable links the generated FMI 3 Model Exchange C sources.

To run on Linux, install a C11 compiler, Python 3, the FMI 3 C headers and a Rumoca CLI with the `fmi3` target. This adapter has been tested with the project's pinned Rumoca commit `cb0267c5f135e9bd0503f90d0529620e45d5b49d` and Rumoca 0.11.0 at `ee7eadeee0dfe28e5b74a7099567291dc282d036`. From the repository root, `nix build --no-link --print-out-paths .#rumoca-cli` selects the compiler from `flake.lock`. The Modelica Standard Library directory should contain Modelica, ModelicaServices and Complex from the repository's pinned 4.1.0 release. The build accepts their release directory names.

```sh
export RUMOCA=/path/to/rumoca
export MODELICA_MODELS_MSL=/path/to/extracted/MSL
export FMI3_INCLUDE=/path/to/fmi-standard/headers
tools/collision_bench/rumoca/build.sh /tmp/rumoca-collision-bench
python3 tools/collision_bench/compare.py --engine Rumoca /tmp/rumoca-collision-bench
```

With OpenModelica installed, the build locates its bundled FMI 3 headers automatically when `FMI3_INCLUDE` is unset. `CC` and `PYTHON` select the native C compiler and Python interpreter. The resulting executable runs without a Modelica installation.

Initialization creates one Model Exchange instance per shape pair. During timing the driver sets all geometry inputs using one FMI call and reads the signed gap in metres using a second. The checksum, FMI dispatch and native gap computation are included. Parsing, compiler startup, initialization, warm-up and result formatting are outside the timed loop. The queries are algebraic, so they require no time integration. The manifest supplies the public value references and instantiation token.
