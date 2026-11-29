# Coal signed-distance benchmark

Run this adapter in the [benchmark shell](../README.md#reproduce).

```sh
cargo xtask collision distance --engine coal
```

Both query types use `coal::distance` with binary64 coordinates and signed distance enabled. The adapter converts the fixture's box half extents to Coal's full side lengths. Each timed call includes geometry dispatch and result construction. One untimed pass supplies the signed gaps printed to stdout. The optional positional repetition count controls the number of timed passes. Stderr reports the elapsed nanoseconds per query and the checksum.

[Coal 3.0.3 distance API](https://github.com/coal-library/coal/blob/v3.0.3/include/coal/distance.h) · [Distance request and result definitions](https://github.com/coal-library/coal/blob/v3.0.3/include/coal/collision_data.h)
