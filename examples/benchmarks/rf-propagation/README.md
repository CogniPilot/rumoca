# Modelica RF sensors and channel propagation

Use Sionna RT v2.2.1
(`cbdf02e`) as the first fixed parity reference. Use the technical report
revision [v3](https://arxiv.org/abs/2504.21719v3) for propagation models and algorithms. Record additions in later releases
as explicit deltas. The v2.2.1 RCS tests include a change to the rotation of
the polarization basis. [Release](https://github.com/NVlabs/sionna-rt/releases/tag/v2.2.1) · [Technical report](https://arxiv.org/abs/2504.21719)

## Model and runtime boundary

Author the scene, radio materials, propagation, antenna, sensing, channel
and derivative equations in Modelica. Consume the same timestamped ECS scene
as rendering, with stable geometry IDs, body-local attachment frames,
velocities and separate optical and RF material data. The compiled host
handles resource storage, uploads, dispatch and presentation. Sionna RT runs
only in the verification harness. Define the Modelica observation tensors
and clock behavior before choosing a browser or native deployment.

Treat 4G/LTE and 5G NR as applications of the RF channel model. Deliver
carrier- and bandwidth-dependent coefficients, delay, Doppler, polarization
and array responses for the waveform models. Sionna PHY and SYS define
separate link- and system-level modeling capabilities. [Sionna package scope](https://nvlabs.github.io/sionna/) · [Ray-traced link example](https://nvlabs.github.io/sionna/v1.2.2/phy/tutorials/Link_Level_Simulations_with_RT.html)

## Capability and acceptance matrix

| Area | Modelica capability | Reference checks |
|---|---|---|
| Scene and controls | Scene and mesh loading and edits, materials, devices, poses, velocity, instancing, orientation, antenna and scattering model registration, solver interaction switches, sampling and capacity controls. Display paths and maps through the shared preview. | Transform and edit the same pinned scenes in both implementations. Verify that endpoints, normals, IDs and units match before evaluating a channel. |
| Path finding | Direct visibility, multi-bounce specular and diffuse paths, thin-slab transmission, first-order edge and wedge diffraction including the lit-region option. Image-method refinement and duplicate removal. Deterministic replay and seeded statistical runs. | Empty scene, blockers, one and two reflectors, slab, wedge, and mixed paths. Compare path identity, interaction coordinates, angles, delay and complex gain across matched inputs. |
| Electromagnetic interactions | Frequency-dependent dielectric permittivity and conductivity, slab thickness, complex polarization basis changes, reflection and transmission coefficients, diffuse scattering patterns and catalog materials. | Check analytic free-space and slab cases, reciprocal path pairs, material and polarization rotation, and representative materials at LTE, sub-6 GHz NR and millimetre-wave NR carriers. |
| Antennas and mobility | Individual antenna elements and synthetic arrays, array geometry and phase, custom and reference patterns, vertical and cross polarization, device and scatterer motion. Export paths, CIR, CFR and sampled taps. | Compare per-element delay, phase, arrival and departure angle, Doppler sign and time evolution. Identify the near-field regime where the synthetic array approximation differs from tracing each element. |
| Coverage maps | Planar and arbitrary-mesh measurement surfaces, path gain, RSS, SINR, array weighting, interference and radio-map sampling. | Match Sionna RT map geometry and units. Compare per-cell power under the same materials and sample budgets, report estimator variance, and test devices outside the map. |
| Radar and integrated sensing | Constant and direction-dependent RCS, multi-point scattering targets, cross-polarization matrices, the upstream TR 38.901 target presets, monostatic and bistatic channels, target occlusion, multipath and background clutter. Expose delay, angle and Doppler for range–Doppler and angle processing. | Calibrated moving point reflector, rotated polarized target, blocked target, multipath, and combined background and sensing channels. Check analytic delay, power and Doppler first. Use the upstream RCS fixtures for target rotation and colocated or separated radios. |
| Sensitivities | Forward and reverse products for differentiable channel and radio-map outputs. Define how path changes affect derivatives and expose where a reference uses fixed path topology. | Compare directional derivatives in smooth cases, check the adjoint identity and validate carefully around blocked paths and diffraction boundaries. Test replay and derivative cost separately. |
| Deployment and reproducibility | Modelica sensor outputs at committed simulation times, CPU reference, compiled GPU kernels, runtime capacity reporting and reproducible fixtures. | Compare CPU and GPU outputs with identical seeds and scene snapshots. Record samples, path count, memory and latency with tolerances chosen per fixture. Document differences before any parity claim. |

Sources for the matrix include the [API inventory](https://nvlabs.github.io/sionna/rt/api/rt.html), [path solver](https://nvlabs.github.io/sionna/rt/api/paths_solvers.html), [radio maps](https://nvlabs.github.io/sionna/rt/api/radio_maps.html), [RCS API](https://nvlabs.github.io/sionna/rt/api/rcs.html) and [radar tutorial](https://nvlabs.github.io/sionna/rt/tutorials/RCS.html).

The first gate is a direct link and a calibrated moving reflector. The
[reference fixture](rf-reference-v2.2.1/README.md) records 24 upstream
results and analytic expectations at 1.8, 3.5 and 28 GHz. Compare the
compiled Modelica outputs against both, using the same wall geometry
to test the ECS scene binding and path visibility.

### Release-specific behavior

- The path solver is the coherent channel reference. Match the coverage
  solver's noncoherent, area-weighted power accumulation separately,
  including path gain, RSS and SINR. Use the channel response for
  fast fading and phase-sensitive comparisons. [Technical report, §4.3](https://arxiv.org/pdf/2504.21719)
- The radar solver traces a transmit leg and a receive leg for each
  scattering point. For v2.2.1 parity, support direct, specular and
  refracted legs. Test target-to-target shadows and the exception for a
  scattering point inside its own target bounds. Include translational
  Doppler from devices, scene objects and targets. Treat rotation-induced
  Doppler, diffuse radar legs and diffracted radar legs as separate
  extensions to the pinned reference. [Sionna RT RCS API](https://nvlabs.github.io/sionna/rt/api/rcs.html)
- Compare LTE and NR propagation using the same path geometry at each
  carrier and validate the resulting channel across the chosen
  subcarriers. Standards-level PHY metrics, coding, modem processing and
  scheduling need separate references and validation. [Sionna PHY](https://nvlabs.github.io/sionna/phy/index.html)

### First integration gate

- Sample the device attachment transforms, velocities and wall geometry from one committed scene time. In the direct fixture the wall blocks the transmitter-to-receiver segment. In the radar fixture it blocks the legs to the moving point reflector. Check both scenes with the wall moved back out of the path on a subsequent sample.
- Expose validity, absolute delay in seconds, Doppler in hertz and complex baseband gain for each path. Compare real and imaginary components, gain magnitude and phase separately. Use absolute delay for the first comparison, since normalizing to the first arrival would turn the only valid path's delay into zero. [Sionna RT path outputs](https://nvlabs.github.io/sionna/rt/api/paths.html)
- Carry the scene timestamp and slot capacity with the Modelica outputs. Check that an occluded path clears its validity in the first sample using the updated scene. Establish the CPU reference before measuring GPU output and dispatch time for the same samples.

Keep the rest of the matrix open after that gate. Treat historical or future features,
including RIS support in older Sionna RT releases, as release-specific
capabilities and identify their reference version before comparing them.

## Modelica reference scene

[ReferenceScene.mo](ReferenceScene.mo) connects the same pose providers to the
renderer and the radio system. Its moving wall takes all paths from clear to
blocked and back. The receiver and reflector positions stay fixed between
these comparisons, with their velocity inputs set to reproduce each reference
snapshot. The regression checks the path outputs and three OFDM subcarriers,
including output retention between sensor samples.

With a Modelica compiler and MSL 4.1.0, load `modelica/Rumoca/package.mo` and
`ReferenceScene.mo`. Simulate `ReferenceScene` through 0.25 s with a 0.01 s
output interval to CSV, then run
`cargo xtask verify rf-reference ReferenceScene_res.csv`.
The check compares visibility, delay, Doppler, power and complex coefficients
against the pinned observations. It also checks the analytic values and output
timestamps. The same CSV contract applies to a trace from the direct-Wasm
runtime.

## PHY and network integration

The Modelica channel-frequency-response function maps each sampled path to
subcarrier offsets and OFDM symbol times. Link-level verification can keep
the resource grid, pilot estimators, equalizers, modem and coding blocks
separate. Start with ideal channel knowledge and an AWGN/QPSK reference
before adding 5G NR uplink features and interference. Use Rumoca.FFT for
sampled OFDM modulation and demodulation. [Sionna PHY](https://nvlabs.github.io/sionna/phy/),
[5G NR uplink tutorial](https://nvlabs.github.io/sionna/phy/tutorials/notebooks/5G_NR_PUSCH.html)

For multi-cell simulation, use a separately calibrated mapping from
post-equalization SINR to block-error rate. That permits slot-level scheduling,
link adaptation, and power control to reuse the same RF scene and link data.
Calibrate by modulation and coding, code-block size, and receiver. Use
link-level captures to check the reduction before comparing multi-cell
throughput, latency and fairness. [Sionna SYS](https://nvlabs.github.io/sionna/sys/),
[PHY abstraction](https://nvlabs.github.io/sionna/sys/api/sionna.sys.PHYAbstraction.html)

## Provenance

The Modelica source and validation harness are Rumoca code under Apache-2.0.
The optional upstream fixture generator uses locally installed Sionna RT and
Mitsuba. The repository records numeric reference observations and their
generator. Sionna and Mitsuba are used only in the separate reference
environment. The PHY and SYS documentation is a design and validation
reference. [Sionna license](https://github.com/NVlabs/sionna/blob/v2.2.1/LICENSE),
[Sionna RT license](https://github.com/NVlabs/sionna-rt/blob/v2.2.1/LICENSE),
[Mitsuba license](https://github.com/mitsuba-renderer/mitsuba3/blob/v3.9.1/LICENSE)
