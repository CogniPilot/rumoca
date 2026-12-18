# Vortex-lattice wing benchmark

Compare Rumoca's `Rumoca.CFD.VortexLattice` with [Zephyr](https://github.com/chrislupp/Zephyr) on the wing of Zephyr's own solver-comparison ladder. Zephyr runs its own adapter, `benchmarks/solver-comparison/zephyr`, from a separate checkout at a pinned revision. Rumoca runs [`VLMWing.mo`](./VLMWing.mo), which builds the same lattice and calls the library solve. No Zephyr source is copied into this repository. [Zephyr's published comparison](https://chrislupp.github.io/Zephyr/docs/verification/performance) · [Rumoca CFD library](../../../../modelica/Rumoca/CFD/package.mo)

## Case

The wing has a 5 m semispan, 1.5 m root chord, 0.6 m tip chord and 25° leading-edge sweep. It is a flat plate at 5° angle of attack, 50 m/s and 1.225 kg/m³, with a 10.5 m² reference area. Each lattice has `nc` chordwise and `ns` spanwise panels per semispan, uniformly spaced, over the full span (`2·nc·ns` panels). The ladder runs from 4 × 8 (64 panels) to 16 × 256 (8,192 panels).

Both tools return the lift coefficient and the near-field induced-drag coefficient. Rumoca's library regularizes each vortex core (`max(0.002, 0.04·min(chord, span))`), so its coefficients differ from Zephyr's by a fraction of a percent. `summarize.py` fails if either differs by more than 1%.

## Timing

Every tool follows the timing protocol of Zephyr's comparison:
- One thread, pinned to one CPU.
- One untimed warm-up, then at least three samples. Samples continue until two seconds have passed, up to fifteen.
- A warm-up longer than 20 s leaves one sample. A first sample longer than 120 s ends the ladder.
- The table reports the median sample.

| Tool | One sample |
|---|---|
| `zephyr` | `Analysis::from_mesh` and `evaluate` in Zephyr's release adapter, without its `parallel` feature |
| `rumoca-c` | One `refresh_algebraics` call of the model compiled with `--target c-ode` and `cc -O3`, through [`c_probe.c`](./c_probe.c) |
| `rumoca-session` | One changed-angle `set_input` and `values` request to a warm `rumoca sim --serve-stdio` session, including the round trip |

Each Rumoca sample changes the angle of attack, so no evaluation can reuse the previous result. Generated C keeps the influence matrix in automatic storage, so `compare.py` runs the probe with an unlimited stack.

## Running

```bash
nix-shell infra/modelica_models/tools/vlm_bench/shell.nix
zephyr=$(infra/modelica_models/tools/vlm_bench/prepare-zephyr.sh /tmp/vlm-bench)
python3 infra/modelica_models/tools/vlm_bench/compare.py \
  --rumoca target/release/rumoca --zephyr "$zephyr" --cpu 2 \
  --tools zephyr rumoca-c rumoca-session --work /tmp/vlm-bench/work --out /tmp/vlm-bench/results
python3 infra/modelica_models/tools/vlm_bench/summarize.py /tmp/vlm-bench/results
```

`--lattices 4x8 8x32` selects part of the ladder. `prepare-zephyr.sh` honours `ZEPHYR_REPOSITORY` and `ZEPHYR_REVISION`. Run on an otherwise idle machine. Other processes on the same host change the absolute times more than the ratios.
