# Coal signed-distance benchmark

Build from the repository root on Linux x86-64 with CPython 3.12, pip and a C++17 compiler. The wheels provide the native library and headers. The executable calls the C++ API directly.

```sh
python3.12 -m pip install --only-binary=:all: --target /tmp/modelica-coal-sdk \
  -r tools/collision_bench/coal/requirements.txt
COAL_DIR=/tmp/modelica-coal-sdk/cmeel.prefix tools/collision_bench/coal/build.sh /tmp/coal-collision-bench
python3.12 tools/collision_bench/compare.py --engine coal /tmp/coal-collision-bench
```

Both query types use `coal::distance` with binary64 coordinates and signed distance enabled. The adapter converts the fixture's box half extents to Coal's full side lengths. Each timed call includes geometry dispatch and result construction. One untimed pass supplies the signed gaps printed to stdout. The optional positional repetition count controls the number of timed passes. Stderr reports the elapsed nanoseconds per query and the checksum.

[Coal 3.0.3 distance API](https://github.com/coal-library/coal/blob/v3.0.3/include/coal/distance.h) · [Distance request and result definitions](https://github.com/coal-library/coal/blob/v3.0.3/include/coal/collision_data.h)
