# Sionna RT radio and radar reference

[generate.py](generate.py) uses Sionna RT 2.2.1 to record 24 cases in
[reference.json](reference.json). The fixture selects the
`llvm_ad_mono_polarized` variant and uses deterministic solver settings
with seed 42. The capture records the installed dependency versions.

On Linux, the existing Python shell supplies LLVM for Dr.Jit and the
native libraries needed by the wheels. Install the pinned Python packages
in a local virtualenv and use the Cargo wrapper for capture.

```sh
nix develop .#python --command python3 -m venv target/rf-reference-venv
nix develop .#python --command target/rf-reference-venv/bin/python -m pip install \
  -r examples/benchmarks/rf-propagation/rf-reference-v2.2.1/requirements.txt
nix develop .#python --command cargo xtask verify python-reference sionna-rt \
  --python target/rf-reference-venv/bin/python > target/rf-reference.json
```

With a host-managed Python, use the same requirements and make the LLVM
shared library available to Dr.Jit.

The cases cover a 32 m isotropic direct radio link and a monostatic radar
view of a 3 m² point reflector 48 m away. Each case uses one vertically
polarized isotropic element per device, a carrier of 1.8, 3.5, or 28 GHz,
and a radial velocity of −6 or +4 m/s. An empty scene admits one path.
A 10 m square wall 16 m from the transmitter blocks that path. Only
line-of-sight legs are enabled.

Two runs produced byte-identical results. In all 12 clear cases the
maximum relative errors against the free-space and point-target
equations were 4.54×10⁻⁸ in delay, 1.37×10⁻⁷ in Doppler and
3.51×10⁻⁷ in power gain. The maximum complex baseband coefficient error
was 0.326% of the analytic magnitude. Compare absolute delay, Doppler
sign, power gain and complex baseband coefficient separately. The 12
blocked cases returned zero valid paths.

The [compiled Modelica scene check](../README.md#modelica-reference-scene)
uses these observations to verify visibility, delay, Doppler and complex gain.
