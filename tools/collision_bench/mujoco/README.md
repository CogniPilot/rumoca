# MuJoCo primitive distance adapter

Run this adapter in the [benchmark shell](../README.md#reproduce).

```sh
cargo xtask collision distance --engine mujoco
```

Supply one whitespace-delimited query per line. Coordinates, radii and box
half-extents are in metres. Radii and extents must be positive. For example,

```text
sphere_sphere 0 0 0 1 3 0 0 1
sphere_box 0 0 0 0.2 0 0 0 2 1 3
```

The results here are 1 m separation and −1.2 m penetration. Standard output
contains one signed distance per case in input order, at 17 significant
digits. The optional repetition count defaults to 1. Standard error reports
`ns/query: NUMBER`.

The C loop calls the registered `mjCOLLISIONFUNC` sphere–sphere and
sphere–box functions. It sets the primitive sizes and world-space centres
for each case. Box axes remain aligned with the world. Each pair's contact
margin exceeds its centre distance, so separated pairs also return a distance.
Timing includes those per-query data writes, collision dispatch and storing
the result. Parsing, model and data allocation, forward kinematics and output
occur outside the timer. This measures primitive narrow-phase queries.
