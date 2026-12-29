# A fast surrogate for the Hobie 16

The performance target is one simulated second in 10 ms of wall time.
At 60 Hz the budget is 167 µs per step, including data movement and both
sail meshes. Use the same clock for training, export, and playback. The accuracy target is a sailing passage under changing
controls. Matching one answer from a known state is a much easier test.

## What the published evidence supports

| Question | Evidence | Design consequence for this boat |
| --- | --- | --- |
| Which motion should the network learn? | [Wang et al., Hybrid Physics-ML Modeling for Marine Vehicle Maneuvering Motions (2024)](https://arxiv.org/abs/2411.13908) combine a physical baseline with learned corrections under disturbances. Their identified hydrodynamic model is vessel specific. | Keep frame rotations, kinematics and known actuator limits explicit. Predict changes to local motion. This leaves heading periodic and avoids learning absolute harbor coordinates. |
| How can waves affect heave and heel? | [Silva and Maki, Data-Driven System Identification of 6-DoF Ship Motion in Waves (2022)](https://arxiv.org/abs/2111.01773) use a moving array of wave probes and a recurrent predictor. | Measure the sea at both hulls. A single average height loses the port–starboard difference and the fore–aft slope. Test on a different wave history. |
| Does the state need memory? | [Pan and Duraisamy, Data-driven Discovery of Closure Models (2018)](https://arxiv.org/abs/1803.09318) show why reducing a dynamical system can introduce dependence on its past. | Retain rates, sheet and traveler state, and recent sea or learned history. A static mapping from current helm and wind cannot distinguish a turn underway from a turn just ordered. |
| How much sail detail must we retain? | [Deparday, Augier and Bot, Journal of Fluids and Structures (2018)](https://doi.org/10.1016/j.jfluidstructs.2018.06.003) found a small number of dominant **pressure** modes on a full-scale downwind sail. Their experiment concerned a different sail. | Check the measured rank of each mesh and pressure field independently. Never assume two modes will reproduce a Hobie sail. |
| How should we animate cloth cheaply? | [Holden et al., Subspace Neural Physics (2019)](https://theorangeduck.com/media/uploads/other_stuff/deep-cloth-paper.pdf) project simulated deformation onto a reduced basis. [Pfaff et al., MeshGraphNets (2021)](https://arxiv.org/abs/2010.03409) learn dynamics on mesh edges. | First remove the large rigid sweep of each sail, learn the remaining deformation in its own frame and transform it back. The two grids have fixed connectivity. Test the cheaper basis decoder before adding graph message passing. |
| How should we train and test? | [Beintema et al., Nonlinear state-space identification using deep encoder networks (2021)](https://proceedings.mlr.press/v144/beintema21a) fit short simulation sections with estimated initial states. [Sanchez-Gonzalez et al., Learning to Simulate Complex Physics (2020)](https://proceedings.mlr.press/v119/sanchez-gonzalez20a.html) report that handling accumulation of prediction error is important for long simulations. | Train on successive steps, then evaluate from launch with no state corrections. Reserve complete passages for validation and testing before fitting normalizers or bases. |

## Tests that distinguish the alternatives

1. Compare keeping the last observation with predicting the next observation.
   Rate sensors, trim, signed speed and the course error across north matter here.
2. With measured trim and measured past motion, reconstruct the two cloth grids
   from a training-only basis. This isolates the error introduced by compression.
   Compare the same rank in hull coordinates and in coordinates rotating with the sail.
3. Feed the surrogate its own predictions. Report the boat's position and course
   drift at several horizons. Use hull-local vertex errors for the 40 main and
   24 jib points so a position error cannot masquerade as cloth deformation.
   Check both local shape and total error after applying the predicted trim.
4. Benchmark the exported equations and the placed scene separately. Include
   the cost of reconstructing the visible sails. Keep cold start, simulation,
   extraction of render data and GPU frame rate distinct.

A model trained on one panel method, range of wind speeds, or control policy
does not establish accuracy for a different method, capsizing, recovery or
collision. Those cases need separate trials. The source of truth for a
comparison here is the detailed simulation. Validation against sea trials would be a separate experiment.
