# Moving Company · AgiBot A3 Ultra training plan

28 December 2026 · Pre-training design · Rumoca Lab

## What counts as a result

Start stationary on the floor. Walk up an empty, straight stairway. Pick up a free carton from the landing, turn 180° on the landing, carry it down, place it inside the lower floor target, let go, and remain standing. The reference flight has ten 150 mm risers and 320 mm treads. The final simulation test uses a 400 × 480 × 360 mm carton loaded to 10 kg. The first courses can be shorter. A trial keeps a single continuous physical state throughout.

The demonstration should separate a rendering preview, a component test, an actual learning run and an unaided rollout of a frozen policy. Only an articulated continuous rollout can pass the task. The simulated 10 kg case does not establish a hardware rating.

## Initial plan before critical review

1. Verify the model inputs. Use the P1 description with its floating base, 51 independent joints, coupled finger joints and collision geometry. Use the same stair blocks, carton dimensions and placement as the ECS world. Check units, joint order, rest pose, handedness, collision filters and inertia at each boundary.
2. Start with a small continuous-action policy that chooses longitudinal push and swing height for known steps. Use an explicit reduced model to check the optimization and viewer plumbing. Independently test the eight-contact, 10 kg lift fixture. Neither test has an articulated robot.
3. Use the released AgiBot SONIC 089 A3-fast tracker as a frozen motion prior for the articulated system. Feed it timed body and joint references, real simulated proprioception, and its previous actions. Learn bounded residual targets, with a separate grasp controller for joints absent from the 29-axis checkpoint. Keep the trajectory reference separate from measured motion.
4. Run first-order action-target updates through short windows in Rumoca. Compile the Modelica transition, observation, reward and policy to CUDA and use the compiler's pullbacks. Clip outlier action gradients relative to the median, normalize target displacement in physical units, and fit repeatedly to fixed targets with Adam. Compare against the unmodified tracker and PPO under the same conditions.
5. Use a sequencer for approach, unloaded climb, pickup, turn, loaded descent and release. Train stages from reachable starts and chain them. Vary geometry, friction, payload and sensor error with increasing difficulty. Defer extra turns between flights.
6. Display actual batches and a selectable individual world, policy update, active worlds, wall throughput, per-world simulated time and GPU usage. Use snapshots from the trainer. Keep the browser outside physics and optimization.
7. Evaluate on unseen worlds. Count each completed stage, falls, edge strikes, slips, missed grips, overloads, dropped cartons and final pose errors. Save the model, course settings, seeds, policy weights, timings and representative failed rollouts.

## Before launching

Read [the adversarial review and revised launch criteria](Review.md). In particular, the simplified footstep model, the vendor tracker alone and a prescribed lift cannot establish whole-body stair carrying.
