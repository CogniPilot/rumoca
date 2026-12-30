# F-16 flight dynamics

**Game-quality, low-fidelity model for game purposes only. Unsuitable for flight training, operational planning, weapons evaluation, or real-world use.** This applies to the aircraft, automatic pilot, optional armament, and all associated effects.

The optional arcade match reads the in-game actors’ positions and the game’s own selection, lock and incoming flags directly. Map symbols, HUD cues, tones and effects are presentation of this state. They have no radar model, sensor input, live tracking feed or external control interface. Ordinary flights omit these cues.

The F-16 Modelica package and its original assets use the [Apache License 2.0](../../../../../LICENSE). See [audio sources and terms](Resources/README.md#sound) for the public-domain engine recording.

[`F16.mo`](F16.mo) is the flyable aircraft plant for both the catalog system and Purdue. The Euler formulation is retained for Stevens and Lewis benchmarks.

`RumPakStd.Entities.F16.English` and `RumPakStd.Entities.F16.F16Euler` are nonlinear 16-state reference plants. `SI` remains the SI entry point for existing models. The plants share their coefficient tables, interpolation, turbine power response, and rate-limited surface actuators. The SI plant converts the airframe and propulsion constants before evaluating forces and moments.

| Quantity | English | SI |
| --- | --- | --- |
| Airspeed, north, east, altitude | ft/s, ft | m/s, m |
| Alpha, beta, roll, pitch, yaw and body rates | rad, rad/s | rad, rad/s |
| Surface deflections and commands | deg | rad |
| Body forces and moments | lbf, lbf·ft | N, N·m |
| Throttle and engine power | 0–1, 0–100 | 0–1, 0–100 |

The packed state order is airspeed, alpha, beta, roll, pitch, yaw, body rates p/q/r, north, east, altitude, power, aileron, elevator, and rudder. Body loads use forward-right-down axes and include gravity. Use a nonzero airspeed away from the wind-axis and Euler-angle singularities. The reference tables use linear interpolation and extrapolate along their outer segments. The reference equations place navigation in feet, compute mass as weight divided by gravity, and store engine power as a percentage.

`Trim` solves for throttle, surface commands, alpha, beta, and pitch at the declared flight condition. Inspect `stateRate` and `commandMargin` before using the result. A negative margin indicates commands outside the model's bounds. `PitchRateTrim` provides a nonzero-rate analysis case.

`RumPakStd.Tests.F16UnitParity` flies both plants through the same 12-second commands. It checks states and body loads after unit conversion. The [user guide](../../../../../docs/user-guide/src/simulation/f16-control-design.md) shows how to trim and linearize with Rumoca.

`F16` applies the same tabulated net wrench to a free MultiBodyLie rigid body. It integrates north-east-down position and velocity, body angular rate, and a body-to-NED quaternion. The output `navigation` contains the extended pose in the order position, velocity, quaternion. The familiar `state` output uses the reference Euler chart for comparison. `LieState.retract` and `LieState.difference` use a 16-component local control-design state. Compare linear models in the same chart along the same moving trim trajectory, with matched actuator inputs, measured outputs, and units. Direct differentiation of the quaternion representation includes an extra radial coordinate.

`actuatorAuthority` scales the aileron, elevator, and rudder actuator rates. Zero holds the realized channel deflection, and a value between zero and one reduces its rate. A jammed channel continues to generate aerodynamic loads at its held deflection. The shared tables describe whole-aircraft forces and moments. The runway model estimates the contributions of each wing, each horizontal tail and the vertical tail. Loss of a surface removes its estimated contribution and associated probe contacts. These estimates have no separate damaged-airframe wind tunnel validation. Detached geometry is visual debris. `RumPakStd.Tests.F16LieParity` exercises shared trajectories, a jammed elevator, and a vertical start.

The runway model uses three damped struts. The nosewheel follows a filtered steering demand with a 0.22 s time constant. A taxi assist limits the commanded turn using the wheelbase and a nominal lateral acceleration of 2.1 m/s². It fades out between 25 and 35 m/s. This is a simulator aid. The coefficients for tire resistance, grip and extra drag are estimates.

The [F-16A/B flap schedule](https://info.publicintelligence.net/USAF-F16.pdf#page=168) is approximated with equivalent airspeed. Gear down or ALT FLAPS (F) commands 20° of symmetric trailing-edge droop below 240 knots, tapering to zero at 370 knots. Aileron commands mix differentially with droop. The [leading-edge schedule](https://dept.aem.umn.edu/~./faculty/balas/darpa_sec/software/F16Manual.pdf#page=6) responds to angle of attack and Mach independently, with −2° commanded on the ground. The lift and drag increments use realized trailing-edge extension. Independent leading-edge aerodynamic tables are unavailable.

Full-retard throttle still uses the tabulated idle thrust. The explicit simulated engine cutoff removes thrust and adds a clean-configuration windmilling drag increment calibrated near 7° angle of attack. The flight manual's approximate no-wind, gear-up reference corresponds to 7 nautical miles per 5,000 feet of descent. [F-16A/B flight manual, flameout glide](https://info.publicintelligence.net/USAF-F16.pdf#page=450)

The tables were transcribed by James Goppert from Brian L. Stevens and Frank L. Lewis, *Aircraft Control and Simulation*, Wiley, 1992, Appendix A. The Modelica port follows the pinned BSD-3-Clause CasADi implementation. [Original book](https://books.google.com/books/about/Aircraft_Control_and_Simulation.html?id=b6dTAAAAMAAJ), [CasADi source](https://github.com/jgoppert/casadi_f16/tree/898f6fd2b032dbbb8a0cfeb52906c2587b557605), [retained license](LICENSE.casadif16)

## Related simulations

- P. Heidlauf, A. Collins, M. Bolender and S. Bak describe the [AeroBenchVV MATLAB and Simulink benchmark](https://github.com/pheidlauf/AeroBenchVV) in [*Verification Challenges in F-16 Ground Collision Avoidance and Other Automated Maneuvers*](https://stanleybak.com/papers/heidlauf2018arch.pdf) (ARCH 2018).
- SC Designs publishes the [F-16 C, D & I Fighting Falcon add-on for Microsoft Flight Simulator](https://www.justflight.com/product/sc-designs-f16-c-d-i-fighting-falcon). Its [simulator manual](https://downloads.justflight.com/support/manuals/SCDesignF-16FightingFalconsManualMSFS.pdf#page=19) describes the cockpit and autopilot modes.

These are independent examples for comparison. Rumoca includes no code or assets from either project.
