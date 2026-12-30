# Velocity2 support certificates

The reference is MuJoCo Warp 3.8.1 `collision_gjk.py`. The result to preserve
is the **vertex reached by its ordered graph walk**, including its cache input.
A mathematically maximal projection can be the wrong answer for this walk.
A rounded comparison can tie, and different starting vertices can lead to
different endpoints.

The loader builds a conservative lookup table from the actual binary32 vertex
positions and the directed adjacency rows. It does this once for each distinct
mesh. `PollenConvex.support` uses a table entry only if exactly one endpoint
remains possible. On every inconclusive query it calls `PollenConvex.walk`
with the original cache, direction, vertices and adjacency order. This shortcut
does not change which collision pairs or prism witnesses are tested.

## Why a unique endpoint is enough

Call a vertex stationary when no outgoing neighbor has a strictly greater
rounded score. The source first scores the neighbors of the cached vertex,
starting at −10³⁰. In the certified range every score is greater than that
sentinel and every row is nonempty. Once a neighbor has been selected, every
further change of selection strictly increases its score. Returning to a
previously scored winner would require a strictly larger score at the same
vertex. Thus a graph of N vertices needs at most N selections and one final
pass. Every endpoint is stationary. This argument does not require convexity,
symmetric edges, or a unique global maximum.

## Bounds used by the loader

The generated CUDA target uses round-to-nearest binary32, explicit fused
multiply-add, precise division and no fast math. Each point coordinate has
absolute value at most one. A larger magnitude disables the table for that
mesh. Let `d` be the already computed local search direction and
`m = max(abs(d))`. All three components must be finite and
`2^-16 ≤ m ≤ 2^16`. Only the table address uses a normalized direction.
The score uses the unmodified local direction.

1. `supportCell` chooses the first maximum-magnitude axis and its sign. In
   cyclic order the other components of `d/m` lie in a square from −1 to +1.
   Quantization divides each axis into 256 equal intervals. With binary32
   unit roundoff `u = 2^-24`, dividing by m and adding one have combined
   absolute error below `4u`. Multiplication by 128 is exact. Floor and
   clamping at the chart edges therefore place the exact normalized
   direction in the selected closed cell enlarged by `2^-18` per coordinate.
   This padding also covers exact cell boundaries and subnormal components.

2. The score for a point p is
   `fma(d.z, p.z, fma(d.x, p.x, d.y*p.y))`. Dividing its absolute rounding
   error by m gives at most
   `(3u / (1 - 3u)) * ||p||₁` plus the subnormal allowance. This follows
   by propagating at most three rounding factors per term. There is no
   overflow in the admitted range. Even three absolute errors of `2^-149`
   amplified by rounding and divided by the smallest m contribute less
   than `2^-130`. The loader uses the larger coefficient `2^-22` and
   includes an absolute allowance in the comparison below.

3. For an outgoing edge p → q let `(a,b,c)` be the cyclic components of
   `q-p`, with the sign of the dominant axis applied to c. For a square
   centered at `(x,y)` with half-width r the loader rejects p only if

   ```
   x*a + y*b + c >
       (r + 2^-18) * (abs(a) + abs(b))
       + 2^-22 * (||p||₁ + ||q||₁) + 3e-14
   ```

   The left side minus the first term on the right bounds the exact
   normalized improvement from below over the enlarged square. The second
   term covers the rounded projections. The final allowance covers
   subnormal errors and evaluating the bound in binary64. Chart centers and
   radii are exact dyadics. With binary64 unit roundoff v, the component
   differences have absolute error at most `2v` each and the sum of the two
   absolute differences at most `8v`. The two point norms and their sum
   contribute less than `32v` before scaling by `2^-22`. The products at the
   center have errors at most `4v` each. Intermediate magnitudes are below
   eight. Including the additions and the right-hand product, the comparison
   error is below `128v < 3e-14`. The strict inequality consequently proves
   the rounded score of q is greater throughout that square. Rejecting the
   entire subtree is safe. All stationary vertices survive to their leaf.

4. Each nonempty certificate lists at most four surviving IDs and six bits
   for mutual edges AB, AC, BC, AD, BD, CD. Only these edges allow a strict
   comparison of the actual rounded scores to eliminate a candidate. A tie
   eliminates neither endpoint. If just one candidate survives it must be
   the stationary endpoint of every original walk. Otherwise the original
   walk decides. Empty lists, excess candidates, and dictionary overflow all
   encode the same fallback.

## Layout and regression checks

The first 35,192 signed 64-bit words retain the original one-based CSR
offsets and zero-based neighbor IDs. Six 256 × 256 charts occupy 98,304 words,
four 15-bit dictionary indices per word in increasing x order. Each of
24,576 dictionary words has six low edge bits and four 13-bit one-based
vertex IDs. Zero is reserved for absence. The complete slice has 158,072
words. The extra table uses 3.75 MiB for the four Velocity2 hulls together.
A module descriptor selects the layout. Legacy kernels use the unchanged
CSR prefix. A separate frame symbol prevents stale loaders from binding
a short buffer to the new kernel.

For height-field contacts the left operand is a six-vertex prism in the
field frame. It has no mesh graph. The zero-row integer array on this port
lets the compiler specialize support and witness selection by shape.
`PollenConvex.ccd` checks that exactly the prism case uses this shape.
The right operand keeps the full mesh graph and its ordered fallback. No
external kernel parameter or support table changes for this specialization.

Run the loader checks from the repository root with

```sh
cargo test --locked -p rumoca-exec-cuda --example backlash_kinematics box_mesh::support
```

They exercise malformed graph rejection, masked edges, overflow, and the
coverage of rounded stationary vertices on a disconnected directed graph.
The following Modelica check exercises the device-side equations through
Rumoca's CPU simulator. It covers packed integer decoding, chart boundaries,
nonadjacent candidates, strict comparisons, cache-dependent ties, prism
feature ordering and coincident-center witnesses.

```sh
bench=examples/benchmarks/microduck_training
rumoca sim "$bench/PollenSupportCheck.mo" -m PollenSupportCheck \
  --source-root "$bench/PollenConvex.mo" \
  --source-root examples/benchmarks/agibot_speed/Agibot089ConvexSupport.mo \
  --source-root modelica/Rumoca --source-root "$MSL" --t-end 0.001
```

The expected `verified` output is one. For the actual binary32 deployment,
also compare the captured contacts and assembled constraint rows with the
pinned Warp replay. The CPU check alone does not establish GPU parity.
