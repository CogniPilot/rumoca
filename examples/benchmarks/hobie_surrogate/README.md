# Hobie 16 surrogate parameters

[Weights.mat](../../../modelica/packs/RumPakStd/Entities/Hobie16/Resources/Weights.mat)
is the single inference checkpoint. Its 26 MAT v4 matrices hold the motion
and sail networks, normalization, limits, load scales and shape bases. The
[Trained package](../../../modelica/packs/RumPakStd/Entities/Hobie16/Surrogate/Trained.mo)
declares their names and dimensions. Rumoca reads the resource during
translation. A prepared session runs without Python or a separate data file.
Fleet boats use the motion network and omit the close-up sail decoder.

The `teacher` constant identifies the SHA-256 digest of the full-physics
session used by `collect.py`. The original training passages, optimizer
state and PyTorch checkpoints are external training inputs. Training on a
newly prepared session can produce a different model.

## Evaluating a candidate

Use `train.py` and `readout.py` on passages from the same teacher. Install
PyTorch, NumPy and SciPy for this offline experiment. Assemble a scratch
library from the repository root and use its own checkpoint for evaluation.

```sh
scratch=$(mktemp -d)
node infra/modelica_models/assemble-library.mjs "$scratch/library" --builtin
hobie="$scratch/library/RumPakStd/Entities/Hobie16"
python examples/benchmarks/hobie_surrogate/export.py motion.pt appearance.pt \
  "$hobie/Resources/Weights.mat"
```

Record the teacher digest printed by the exporter in the scratch library's
`Trained.mo`. Adjust the width and shape counts there if training changed
the network dimensions. With the standard library on `MODELICAPATH`,
prepare the replay and compare every exported matrix and the predicted
motion and geometry on a held-out trace.

```sh
rumoca sim prepare "$hobie/Surrogate/Replay.mo" --source-root "$scratch/library" \
  -m RumPakStd.Entities.Hobie16.Surrogate.Replay -o "$scratch/replay.rumsim"
python examples/benchmarks/hobie_surrogate/verify_export.py "$(command -v rumoca)" \
  "$scratch/replay.rumsim" motion.pt appearance.pt validation.npz \
  --checkpoint "$hobie/Resources/Weights.mat"
```

The separate `export_operators.py` experiment fits affine or quadratic
models. Its output directory mirrors the `Hobie16` directory. Copy the
experimental `Surrogate` equations and `Resources/Weights.mat` together
into a fresh scratch library when comparing those model structures.

Keep training data, intermediate checkpoints, experimental sources and
prepared sessions outside the source tree.
