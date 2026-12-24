# Sionna RT radio and radar reference

[generate.py](generate.py) uses Sionna RT 2.2.1 to record 24 cases in
[reference.json](reference.json). Use a local Python environment with
`sionna-rt==2.2.1` and LLVM. The fixture selects the
`llvm_ad_mono_polarized` variant and uses deterministic solver settings
with seed 42. The capture records the installed dependency versions.

Use the existing Python shell for setup and the Cargo wrapper for capture.
Install the pinned reference package in a local virtualenv:

```sh
nix develop .#python --command python3 -m venv target/rf-reference-venv
target/rf-reference-venv/bin/python -m pip install 'sionna-rt==2.2.1'
nix develop .#python --command cargo xtask verify python-reference sionna-rt \
  --python target/rf-reference-venv/bin/python > target/rf-reference.json
```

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

Use these inputs for the first Modelica acceptance tests. The fixture
records upstream results only. The ECS binding and compiled Modelica
outputs are pending.
