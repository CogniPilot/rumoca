# OpenModelica collision benchmark

Build on a Linux host with OpenModelica, GNU Make and a C compiler. The repository's OpenModelica 1.27.0 CI image supplies all three. When using the pinned MSL archive, set `MODELICA_MODELS_MSL` to its extracted directory. With that variable unset, OpenModelica uses its installed Modelica 4.1.0 library.

```sh
tools/collision_bench/modelica/build.sh /tmp/modelica-collision-bench
python3 tools/collision_bench/compare.py --engine OpenModelica /tmp/modelica-collision-bench
```

The build translates `Collision.sphereSphere` and `Collision.sphereBox` from this checkout, then links their generated C with OpenModelica's runtime. The executable needs that runtime on the machine where it runs. `OMC`, `CC` and `MAKE` can select tool executables.

Each Modelica wrapper takes world coordinates, uses identity orientation for the box and returns the generated contact point's signed gap in metres. The driver warms up with one pass over all cases, then times native calls with a monotonic clock. Timing includes the OpenModelica wrapper, its runtime arrays and the checksum. Input parsing, code generation, initialization and result formatting happen outside the timed loop.
