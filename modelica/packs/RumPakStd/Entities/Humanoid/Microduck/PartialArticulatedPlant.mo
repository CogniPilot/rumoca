// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humanoid.Microduck;
partial model PartialArticulatedPlant "Physical parameters, controls and sampled state of the 15-hinge robot"
  import A = RumPakStd.Entities.Humanoid.Microduck.ArticulatedMechanics;
  extends PartialArticulatedDynamics;
  parameter Integer physicsStepsPerTick(min=1,max=4) = 1;
  parameter Real initialAcceleration[A.dofs] = zeros(A.dofs);
  parameter Boolean useWarmStart = true;

  replaceable function integrateVelocity = Rumoca.MultiBodyLie.Integration.dampedEulerVelocity
    constrainedby Rumoca.MultiBodyLie.Integration.VelocityStep
    "Advance the generalized velocities used by the configuration update";

  discrete output Integer contactCount(start=0,fixed=true) "Active contact points at the last substep";
  discrete output Real soleForce[2](each start=0,each fixed=true) "Actual vertical ENU contact load of each sole";
  discrete output Boolean solverConverged(start=true,fixed=true);

protected
  constant Real step(unit="s") = 0.005;
  final parameter Real period(unit="s") = physicsStepsPerTick * step;
  discrete Boolean stepped(start=false,fixed=true);
  discrete Real q[A.positions](each start=0,each fixed=true);
  discrete Real v[A.dofs](each start=0,each fixed=true);
  discrete Real a[A.dofs](each start=0,each fixed=true);

equation
  position = if stepped then q else initialPosition;
  velocity = if stepped then v else initialVelocity;
  acceleration = if stepped then a else initialAcceleration;
end PartialArticulatedPlant;
