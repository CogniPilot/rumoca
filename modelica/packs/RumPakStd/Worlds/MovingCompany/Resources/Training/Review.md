# Can the AgiBot carry a carton down stairs?

**Adversarial review · 28 December 2026 · Before the first training update**

**Hold the full training run.** The most informative next experiment is a single articulated AgiBot lifting and holding a free, light carton on level ground. In parallel, test one unloaded step up and back down. Either can disprove a necessary assumption cheaply. Scale only after both work. A learned stride in the simplified model would tell us very little about either.

## What would fool us?

| Claim to challenge | How the demonstration could look successful | Test that would expose it |
| --- | --- | --- |
| The robot climbed | The reduced stride model adds the next riser height automatically. It has no sideways balance, ankle torque or foot collision. | Log root work and foot contacts. An unpowered robot cannot climb. A toe driven into a vertical face must be stopped or deflected. |
| The policy grasped the carton | Prescribed fingers move under the rim. The carton rises even if no arm can supply the load. | Use real joint drives and equal and opposite wrist and base reactions. Withdraw both hands in midair. The carton must fall. |
| The grip is realistic | A finger penetrates the cardboard, or the box catches on a numerical seam. The original corner contacts missed a stair edge under a broad face. | Sweep actual fingers through both slots, block the slots and repeat. Slide a tilted carton across a nosing. Test the whole swept volume for penetration independently. |
| The controller learned | Reference playback, a timer, or a reset supplies the hard transition. | Compare the same starts with residuals disabled, permuted and learned. Perturb the carton and interrupt a step. Require measured completion before a phase can change. |
| The gradients are useful | A one-step derivative agrees at a fixed contact while a nearby policy changes which foot lands first. | Test the return of a feedback rollout under signed perturbations. Separate unchanged contact sequences, switches and grazing contacts. |
| Training is fast | The viewer draws 4,096 static copies or counts padded and terminated lanes. | Count real active policy transitions from the trainer. Include the backward pass, target formation, optimizer and resets. Show live state timestamps. |

**First correction to the plan.** Skip learning on the two-action stride proxy as a prerequisite. Use it only for checking code generation and telemetry. Keep the viewer marked Preview until the displayed poses and carton transforms come from the articulated solver. The 4 pm review should show which prerequisites passed and where the first failure occurred. A successful carry by then is uncertain.

## A collision the policy could exploit

**The old carton missed a stair edge.** At a 12° tilt over the first tread, eight corner spheres gave zero reaction for all six sizes despite 19.56 mm overlap along the separating axis. A policy could learn to slide the middle of the carton through the step. This was a fixed-pose failure.

**Test.** With the ground present, place the centre of the bottom face over the nosing. Cross six sizes, pitches of 6°, 12° and 18°, and in-plane rotations of 0°, 45° and 90°. Count upward reactions above 1 N at three imposed vertical overlaps. Check 10 mm clearance separately. Use the same contact law throughout. The extra supports were four capsules of radius 25 mm.

| Contact representation | 0.5 mm | 3 mm | 20 mm | Flat force |
| --- | --- | --- | --- | --- |
| Original corners | 6 / 54 | 8 / 54 | 16 / 54 | 200 N |
| Extra supports, 1.5 mm inset | 6 / 54 | 54 / 54 | 54 / 54 | 200 N |
| Extra supports, 0.6 mm inset | 54 / 54 | 54 / 54 | 54 / 54 | 321 N |
| Extra supports, flush | 54 / 54 | 54 / 54 | 54 / 54 | 500 N |
| Clipped box faces | 54 / 54 | 54 / 54 | 54 / 54 | 200 N |

**What changed.** The extra supports missed contacts or stiffened the half-supported, 1 mm flat test. The new ECS box envelope contacts scenery only. The hand colliders still see the open 122 × 42 mm slots. Face clipping retains up to four contacts, with a separate edge case. Scaling by the covered fraction of the smaller projected face restored the flat control from 400 N to 200 N. Compare [MuJoCo's box contact algorithm](https://github.com/google-deepmind/mujoco/blob/main/src/engine/engine_collision_box.c#L555-L570) and [Drake's hydroelastic contact](https://drake.mit.edu/doxygen_cxx/group__hydroelastic__user__guide.html) for other ways to model a contact patch.

**Independent angles.** At pitches 7°, 11° and 15° and rotations 22°, 81° and 140°, OpenModelica recorded 162 / 162 reactions with clipped faces and 43 / 162 with corners. Neither angle set triggered any of its 54 clearance controls. These tests check contact presence and one load, leaving force distribution, torque, slip, impacts, timestep sensitivity and contact derivatives open.

## Evidence for the controller choice

**Use a motion prior with a separate grasp command.** The [AgiBot SONIC release](https://github.com/AgibotTech/sonic_for_a3) describes 089 as an A3 checkpoint tuned for A3 and A3 Ultra, with a rigid foot, dynamic ankle, drive limits and delays. Rumoca's 29-axis interface has no finger outputs. Check playback over a sequence with the correct joint order, ten-frame history, previous command, reference timing, gains and ankle mapping. Compare the recurrent input and joint targets at each step to the vendor reference. A single matching inference is insufficient.

[ResMimic](https://arxiv.org/abs/2510.05070) supports learning corrections around a frozen tracker. [Workhorse](https://arxiv.org/abs/2610.09117) separates planning for the torso, wrists and feet from tracking. Together these suggest an A3-feasible motion reference, bounded body corrections and a small set of finger position commands that respect the actual couplings. Before learning, solve for reachable landing, squat, grasp, turn and release poses. If the wrists cannot reach the slots without losing support or exceeding limits, change the grasp or report the task infeasible. Do not silently raise the carton.

**Treat contact as an outcome.** [Keep-In-Touch](https://arxiv.org/abs/2612.37691) reports that similar delivery rates can hide very different grasp fidelity. Score intended finger contacts and unintended body contacts separately. If a torso-assisted carry is needed, name and evaluate it separately. [HAIC, appendix p. 14](https://arxiv.org/pdf/2602.11758#page=14) is strong precedent for carrying over terrain, but its box is 1.3 kg. [FALCON](https://arxiv.org/abs/2505.06776) motivates force progression subject to joint limits. [LALO](https://arxiv.org/abs/2603.14308) motivates history for load adaptation. Neither a static test nor doubling a single-arm figure from the [A3 Ultra overview](https://open.agibot.com/docs/en/aimdk/a3-ultra/v3_3/dev_guide/01-a3_overview) establishes dynamic two-handed capacity. Keep 10 kg a simulation stress case.

**Train the handoffs.** [Digit box transport](https://arxiv.org/abs/2310.03191) supports sequencing skills. It does not establish floor pickup and loaded descent. [Phase-conditioned policy optimization](https://arxiv.org/abs/2610.36270) provides a credible competing design with shared behavior, phase-specific rewards, a phase-aware critic and intermediate starts. Use one shared residual policy conditioned on measured phase first. As [ResetBot](https://arxiv.org/abs/2612.31359) emphasizes, restore actuator targets and controller history with the physical state. Save starts from feasible rollouts, including hand load, ankle state, previous actions and contact solver history. Hold them briefly to reject unsupported resets. Final evaluation starts at the bottom without intervention.

**Separate terrain knowledge from perception.** Use true base and carton poses and a local elevation map derived from the ECS solids in the first experiment, tagged as privileged simulation inputs. Give SONIC its expected proprioception. Feed the residual active phase, local route and target poses, tracking errors and recent joint and inertial observations. Withhold mass, future contact events and exact contact impulses from the deployed actor. Measure slips, clearance and force for diagnostics. Keep training and test input channels identical within each comparison.

[FastStair](https://arxiv.org/abs/2601.10365) supports guided ascent. [Omnidirectional stair locomotion](https://arxiv.org/abs/2603.07928) addresses blind spots with a rolling elevation map and a dense pre-contact foothold cost. [Under-base reconstruction](https://arxiv.org/abs/2512.07464) illustrates the sensing burden under the torso. Test an empty climb and a loaded descent independently. Later mask the carried box, limit range and field of view, add timestamps, map confidence, latency and drift consistent with the [A3 Ultra sensor interfaces](https://open.agibot.com/docs/en/aimdk/a3-ultra/v3_3/dev_guide/07-06-sensor_data). Require a stop when the next foothold is unknown. Perfect pose and collision geometry do not demonstrate perception or safe real-world use.

## Which gradients are trustworthy?

**Yes, NablaEngine differentiates through contact.** The [NablaEngine paper](https://arxiv.org/abs/2612.14423) differentiates the converged convex soft-contact solve and replays collision geometry in the backward pass. [∇PO](https://arxiv.org/abs/2611.39503) uses those sensitivities to improve actions and fit a policy. Clipping and regression stabilize optimization. They cannot supply missing derivatives. The widely cited speed is for a different task, including G1 motion tracking. It supplies no time estimate for learning a new grasp and a loaded stair descent on an RTX 3090.

Rumoca's carton probes use a regularized compliant force law. The existing G1 implicit adjoint and the new explicit probes exercise different equations. The latter restrict sphere centres or aligned capsule axes to the exterior of a panel. They do not cover a rotating robot hand, a contact manifold between bodies or a coupled fall. The new box manifold has only been tested in forward simulation. Differentiate the same dynamics that generate the rollout. Verify geometry, contact force, joint reaction and integration together before calling the run differentiable.

**Measured before training**

| Check | Observation | Remaining risk |
| --- | --- | --- |
| Axis-aligned finger and tread probes | Worst scaled error against finite differences was 9.33 × 10⁻¹⁰ in FP64 and 4.61 × 10⁻⁵ in FP32. | A few fixed contact configurations cannot certify the whole scene. |
| Tread feature switch | Left and right derivatives of horizontal force were 0 and 3,900.374 N/m. AD returned 3,900.181 N/m. | AD followed one branch. Averaging the sides would fail to describe either. |
| Eight prescribed fingers, free 10 kg carton | At 1 s the vertical model rose 105.91 mm. Its load derivative was 9.80665 N/kg. Independent OpenModelica ECS perturbations gave 9.80669 N/kg. | Static force balance makes this an easy check. It excludes actuator effort, lateral stability and hand alignment. |
| During the lift, at 0.4 s | Height sensitivity to commanded stroke was 0.499998 in the vertical model and 0.499997 from the ECS perturbations. | Test timed impacts, friction reversal, rotation, separation and missed contacts next. |

The device check uses a scalar projection of the outputs. For a scaled input direction, compare AD against centered differences at h and h/2 with Richardson extrapolation, h = 10⁻⁴. Divide the absolute discrepancy by the larger of one and the magnitude of the extrapolated derivative. The independent ECS check uses ±20 μm of stroke and ±0.01 kg of mass. The native general DAE run timed out, so the independent ECS column uses OpenModelica. None of these measurements includes a policy update.

**The diagnostic also differs from ∇PO.** Its reverse sweep starts with zero terminal value, ends at a failure, and clips only the pooled action gradients. [Algorithm 1 and Table 10](https://arxiv.org/pdf/2611.39503#page=12) include a terminal critic on surviving lanes and report a useful pooled-only clipping ablation. Run a matched ablation on the A3 before discarding in-sweep clipping. Verify raw gradients before clipping. Compare the direction after clipping by its realized return.

## Gradient protocol before the first update

1. **Reproduce the forward step.** Capture state, commands, active pairs, closest features, friction mode, solver residuals, saturation, phase and termination. Replay the same step on CPU in double precision and on GPU. Require matching contact identities off boundaries, finite quantities and action–reaction balance in one common frame. Reject dropped contacts or solver overflows. Repeat with half the timestep.
2. **Check the full map.** Sample rest, approach, toe strike, edge support, slip, insertion, grip, turn, release and missed grasp. On fixed contact branches use at least 32 seeded directions per case, including joint state, controller history, action, mass, friction and policy weights. Check the JVP/VJP inner-product identity and an independent finite difference of return through 1, 4 and 16 control intervals, including the feedback path. Sweep scaled h from 10⁻² to 10⁻⁶. Require a stable region, worst scaled error below 10⁻⁵ in FP64 and 2 × 10⁻³ in FP32 on the smooth fixtures, and [quadratic Taylor remainder decay](https://dolfin-adjoint.github.io/dolfin-adjoint/documentation/verification.html) before the roundoff floor. Investigate every failure.
3. **Do not hide switches.** Record the fraction that change contact sequence, clip, fall or reset. Use both one-sided derivatives. Keep those cases in the behavioral score. Treat no-contact gradients and termination bonuses as potentially uninformative. Use continuous approach and clearance terms. Differentiate through neither reset nor terminal padding.
4. **Check the direction in the simulator.** On identical starts compare small positive and negative action corrections to no change and norm-matched random changes. Evaluate the actual return, including falls. Require a positive lower bound on paired improvement over no change and random changes at a preselected step on held-out validation starts. Use a 95% paired bootstrap over independently sampled starts, keeping perturbations of each start together. If this fails, shorten the window or use phase-conditioned PPO for that phase.
5. **Separate research variants.** [Zhong et al.](https://proceedings.mlr.press/v211/zhong23a.html) illustrate errors from changing contact normals and impact timing. [Hybrid transition corrections](https://arxiv.org/abs/2612.17195) motivate testing event-time sensitivities when events move. Such a correction needs a compatible event model and a time-refinement check. Never add it twice or present it as exact AD of a different fixed-step map. Test [bundled gradients](https://arxiv.org/abs/2609.30951) only if stiffness makes the direction noisy. [Recent randomized smoothing analysis](https://arxiv.org/abs/2612.22624) explains why simply averaging pathwise derivatives can miss jump terms. Report surrogate results separately.

## Revised experiment and stop rules

These are proposed simulation acceptance thresholds, chosen before fitting. They are not hardware specifications or published success rates. Freeze them with the run manifest before fitting and record any later changes as a new experiment.

| Order | Experiment | Required evidence before expanding |
| --- | --- | --- |
| 0 | One world, no learning | Reproduce the tracker, verify the ECS connections below, pass the forward and gradient checks. Test natural settling, foot impacts, a blocked grip and an unsupported release. |
| 1A | Flat pickup with a 1.3 kg carton | Lift the bottom at least 0.10 m using both hands. Maintain two-sided support for 2 s, with less than 0.02 m of slip and no floor contact. Release deliberately. |
| 1B | Empty, first one step, then three | Step up and down, remain upright at rest for 1 s and log toe clearance, footprint support and edge collisions. A height lookup alone cannot pass. |
| 2 | Carry and turn on a landing | Test a 180° heading change within 10° while keeping the carton supported. Reject dragging, body penetration, off-landing shortcuts and resets. |
| 3 | Loaded descent and placement | Descend one, then three steps. Place all four bottom corners within the 0.73 m square target, with centre error ≤0.10 m. Require no hand support, speed below 0.05 m/s, tilt below 10° and upright robot for the last 2 s. |
| 4 | Continuous full course | Start below the stairs. Approach, climb, pick up, turn, descend, place and disengage, all within 60 s. Run the nominal ten steps and the held-out variants. Report each mass independently. |

**Hard failures.** Count falls, invalid contacts, uncommanded loss of support, nonfinite state, penetration through a thin panel, disabled torque limits, overflow and timeout as failures. Record saturation duration and actuator effort. Reject a grasp with the carton supported by the stair. Record grounded and airborne intervals from contact impulses. A run cannot pass from reward alone.

**Curriculum.** Start at nominal geometry on short flights, then advance through 1.3, 3, 5, 7.5 and 10 kg. Require at least 45 successes out of 50 fresh validation starts at each predecessor skill before promoting. Rehearse earlier skills and chain them from their own endpoints. If two successive evaluations deteriorate, revert to the last passing weights and inspect the failure trace. Include variations in rise (0.11–0.18 m), tread (0.30–0.37 m), placement, friction, box size and drive delay progressively. Validate dimensional reachability for each of the six cartons. Record exclusions before training. Reserve unseen parameter combinations, including the heavy, tall and short-tread cases. Intermediate turns belong to a later experiment. Retain the loaded turnaround on every full course.

## Implementation and measurement

**Blockers in the current code.** Relative to the Rumoca tree, inspect `modelica/packs/RumPakStd/Entities/AgibotA3Ultra/` and `modelica/packs/RumPakStd/Worlds/MovingCompany/`.

- `VelocityTrainingPlant.mo` selects a plane. Moving Company selects the ECS stair solids for the AgiBot sole spheres. Check simultaneous support, friction, heel and shin strikes, self contacts and face transitions before relying on a trajectory.
- `AgibotHandling.mo` connects 24 frames to the carton and returns their loads to the floating robot. Isolated tests are on the next page. Verify the coupled response to moving impacts, insertion, slip and an unsupported release. The revised box manifold passed the static stair checks.
- `Ascent.mo` has two outputs controlling push and clearance. Its stride rate is not a robot control rate. `Checks.Lift` prescribes fingers. Keep both as diagnostics. Neither passes gate 0.

**Optimizer.** First test bounded residual action targets with short closed-loop reverse sweeps. Backpropagate through the frozen tracker's inputs and history while holding its weights fixed. Follow the [∇PO implementation](https://github.com/sailab-ai/NablaPO) for clipping per-sample gradients by the live batch median, scaling corrections in physical action units and fitting fixed targets repeatedly. Exclude padding and log zero-gradient fractions. Keep joint, wrist and finger scales separate. Use a phase-conditioned terminal value for surviving windows once validated. Label the zero-bootstrap control separately. Tune horizon and trust radius on validation starts only. Compare with frozen tracking and phase-conditioned PPO on the same actuator model, starts, rewards, sensing, control rate and task. Report tuning budgets. No cross-engine speed claim is warranted from a different contact law or optimizer.

**Measurement.** Use native Rumoca Modelica and Rust with CUDA, the flake environment and cargo xtask for benchmark runs. Record commit and dirty diff, checkpoint hash, target, driver, seeds, hardware occupancy, clocks and competing load. Keep CPU affinity on cores 12–17. Time cold model compilation separately against the 10 s goal. First run one world, then increase batch size while measuring sustainable wall throughput and peak memory. Compare a fixed 4,096-world run only if it fits. Select the best validated throughput under a memory reserve, then confirm with independent repetitions.

Report active decisions divided by elapsed wall time, physics substeps separately, and per-instance real-time factor as total simulated seconds divided by allocated worlds and wall seconds. Report checkpoint time to the same held-out success threshold, including failures to reach it. Compare viewer off and on with asynchronous snapshots. Display one or all actual lanes, active and allocated counts, dropped frames, GPU utilization and memory. Separate initialization, warmup, training and evaluation. Never count a reset, a stale pose or a render frame as a step.

**Final test.** Use at least three independently trained seeds and 100 fixed, disjoint test starts per seed and mass, paired across methods. Freeze weights and evaluate without privileged resets or assistance. Publish per-seed counts, each phase's conditional success, end-to-end success, time, drops, falls, energy and failures. Give binomial intervals per seed and show between-seed spread. Increase the seed count before claiming a small advantage. Do not reuse the final test starts for promotion. Report the first unedited success alongside representative failures.

## What can be seen today?

![Prescribed lift replay](lift.png)

**Prescribed 10 kg lift.** Orange capsules in the replay follow eight commanded paths. The carton moves in response to collision forces and gravity. At one second it had risen 105.9 mm and the fingertips carried 98.07 N. This OpenModelica reference used about 147 s of wall time. Playback samples the result every 5 ms. No robot policy was running.

**Actual hand geometry.** The Rust importer selected six boxes and 18 cylinders from the [AgiBot P1 model](https://github.com/AgibotTech/A3-A3U-robot-model/tree/4a7d69bd5d09a1d4f92e3954dcd60bfbb98d2a77/a3_ultra_p1d0). The cylinder approximations preserve tip-to-tip length and radius but round the ends. Check the missing rims, wrist housings and self-contact before accepting a grasp.

| Test | Observed in OpenModelica |
| --- | --- |
| 24 frames, 33 pose and velocity samples | Tree propagation agreed with point Jacobians. Maximum absolute error in generalized load was 4.0 × 10⁻¹⁵. |
| 18 finger capsules tested separately at both slots | All 36 cases reacted at 0.1 mm compression. The largest residual force component at 2 mm clearance was below 2 × 10⁻⁸ N. |
| Virtual work of each measured load | Central differences of link motion agreed with joint power within 1.9 × 10⁻¹⁰ W. The wrench was held fixed. This does not differentiate the contact law. |

**What remains open.** OpenModelica checked the original 8,763-equation assembly but could not generate a complete simulator. Rumoca completed a short unpowered test with simplified foot contacts. The full constraint solver still spends minutes on dependency analysis before simulation.

## What happened when both hands touched the box?

**The force reached the robot.** We ran the imported 64-body AgiBot with 51 independent hinges, 24 hand collision frames and a free 10 kg carton in Rumoca's CPU solver. The motors were off. Each hand started slightly inside a box face, away from the handholds. This deliberately creates an impulse-like force to test the connection.

| Check | Observation |
| --- | --- |
| Imported standing pose | The lowest sole was 122.8 mm above the floor. We reset the base using all 26 sole spheres, keeping the joint angles. The lowest gap became zero to roundoff. |
| Both soles compressed 1 mm | Initial downward acceleration fell from 9.81 to 9.00 m/s². The floor reacted, but the passive robot was still falling. |
| Two fingers in contact | The horizontal forces were 48.33 and 216.63 N. The carton received 264.96 N and the robot received the opposite force. |
| Same pose, box 5 mm farther away | Reaction stayed below 5 × 10⁻¹² N. |

**Balance.** Over five recorded samples in 100 µs, the net internal force was zero. The largest moment imbalance about the pelvis was 1.59 × 10⁻¹⁴ N m and the largest power mismatch was 1.12 × 10⁻¹⁶ W or less. All 8,763 recorded variables stayed finite. The clean build reproduced the selected trace exactly.

**Stair geometry.** The same 26 spheres now query the ECS floor and stair boxes. Rumoca and OpenModelica each checked seven probe positions at 21 times. The largest gap, normal component or arm error was below 5 × 10⁻¹⁶ in its respective units. The imported leading toe then overlapped the first riser by 1.0004 mm, with the soles 10 mm above the floor. The horizontal reaction was −20.008 N. Moving the robot back 2 mm gave zero reaction. Each sphere returns its deepest contact. Simultaneous support on two faces still needs testing.

**Scope.** The new model records 9,261 variables including the stair queries. The two finest runs reproduced carton force within 1.2 × 10⁻¹³ N of the corresponding earlier tests. The feet used point penalty forces. There is no sustained grasp or policy update. CPU wall times include startup and cannot predict GPU training throughput.

## How much does the timestep matter?

**Both hands were still pressing at 100 µs.** A coarse integration step made one finger appear to lose contact. The first CLI runs changed only the recording interval. We repeated the test with explicit RK4 step sizes and a common endpoint. The carton was unsupported throughout.

| Step (µs) | Horizontal force (N) | Horizontal speed (mm/s) | Finger 16 load (N) |
| --- | --- | --- | --- |
| 50 | 12.4067 | 0.76535 | 0 |
| 12.5 | 34.2145 | 0.69603 | 12.1897 |
| 3.125 | 36.3587 | 0.91782 | 14.3619 |
| 0.78125 | 36.25685 | 0.921104 | 14.26118 |
| 0.390625 | 36.25670 | 0.921108 | 14.26103 |

![Horizontal load on the carton](contact-pulse.svg)

**Command sensitivity.** We applied constant joint 32 torques of ±0.010 and ±0.005 N m in separate runs. Both contacts remained loaded at all 257 samples. At 100 µs the centered force slopes were −31.07247 and −31.07423 N per N m, a change of 0.0057%. The corresponding velocity slopes changed by 0.0016%. These finite differences cover a single starting pose and one command axis. We still need to check the reverse derivative and contact switches.

**Implication for training.** A short impact that settles under refinement does not justify a 5 ms explicit physics step. Check the coupled solver, impulses, force limits and longer trajectories before using this response for a policy update.
