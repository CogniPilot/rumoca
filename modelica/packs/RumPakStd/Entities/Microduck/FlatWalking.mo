// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Microduck;
package FlatWalking "Flat-ground velocity tracking for the native MicroDuck trainer"
  import A = RumPakStd.Entities.Microduck.ArticulatedMechanics;
  import Quat = Rumoca.LieGroups.SO3.Quat;
  import Tracking = Rumoca.ReinforcementLearning.VelocityTracking;
  import Ground = Rumoca.Collision.MeshPlane;

  constant Integer observations = 9 + 3*RumPakStd.Entities.Microduck.ArticulatedMechanics.hinges;
  constant Integer pollenStateAndTwist = 9 + 3*A.hinges;
  constant Integer pollenActorObservations = pollenStateAndTwist + 11;
  constant Integer pollenCriticObservations = pollenActorObservations + 15;
  constant Integer headJoints[4] = 6:9 "Neck pitch, head pitch, head yaw and head roll in actuator order";
  constant Real controlStep(unit="s") = 0.020;
  constant Real spawnHeight(unit="m") = 0.11812345278128612;
  constant Real spawn[A.positions] = cat(1,{0,0,spawnHeight,1,0,0,0},A.home);
  constant Integer footBody[2] = {6,16};
  constant Real soleOffset[3](each unit="m") = {0,-0.0238146,-0.0140852};
  constant Real soleToBody[2,3,3] = {[-1,0,0;0,0,1;0,1,0],[1,0,0;0,0,1;0,-1,0]};
  constant Real soleCorners[4,3](each unit="m") =
    {{-0.035,-0.020,0},{-0.035,0.020,0},{0.035,-0.020,0},{0.035,0.020,0}};
  constant Real soleRadius(unit="m") = 0.003;
  constant Integer physicsSubsteps = 4 "Physics steps per policy action";
  constant Real soleSamples[2,4,3] =
    {{soleOffset+soleToBody[foot,:,:]*soleCorners[corner,:] for corner in 1:4} for foot in 1:2}
    "Sole sphere centres in the two foot frames";

  record Commands "Commands in the Pollen mouth-v1 observation layout"
    Real twist[3] "Forward and lateral velocity and yaw rate";
    Real headPose[4](each unit="rad") "Deltas from the reference neck and head angles";
    Real bodyPose[6] "Position and orientation deltas from nominal standing";
    Real mouth(unit="rad") "Commanded mouth angle";
  end Commands;

  function pollenActorObservation "Pack conditioned sensor and command channels in Pollen mouth-v1 order"
    input Real gyro[3];
    input Real projectedGravity[3];
    input Real relativeJointPosition[A.hinges];
    input Real jointVelocity[A.hinges];
    input Real previousAction[A.hinges];
    input Commands command;
    output Real observation[pollenActorObservations];
  algorithm
    observation := cat(1,gyro,projectedGravity,relativeJointPosition,jointVelocity,previousAction,
      command.twist,command.headPose,command.bodyPose,{command.mouth});
  end pollenActorObservation;

  function pollenCriticObservation "Pack uncorrupted signals and privileged foot measurements in Pollen critic order"
    input Real sensorAndCommandChannels[pollenActorObservations]
      "Uncorrupted channels packed by pollenActorObservation";
    input Real baseLinearVelocity[3];
    input Real footHeight[2];
    input Real footAirTime[2];
    input Real footContact[2];
    input Real footContactForces[6];
    output Real observation[pollenCriticObservations];
  algorithm
    observation := cat(1,baseLinearVelocity,sensorAndCommandChannels[1:pollenStateAndTwist],
      footHeight,footAirTime,footContact,footContactForces,
      sensorAndCommandChannels[pollenStateAndTwist+1:pollenActorObservations]);
  end pollenCriticObservation;

  function headPoseTracking "Mean per-joint Gaussian reward for the four commanded head angles"
    input Real position[A.hinges](each unit="rad");
    input Real reference[A.hinges](each unit="rad");
    input Real command[4](each unit="rad");
    input Real tolerance(unit="rad",min=0) = 0.5;
    output Real score;
  protected
    Real error[4];
  algorithm
    error := position[headJoints]-reference[headJoints]-command;
    score := sum(exp(-(error/tolerance).^2))/size(headJoints,1);
  end headPoseTracking;

  function observe "Assemble command, body gyro and gravity, relative joint angles, joint rates and previous action"
    input Real configuration[A.positions];
    input Real velocity[A.dofs];
    input Real command[3] "Body-frame forward and lateral speed and yaw rate";
    input Real previousAction[A.hinges];
    output Real observation[observations];
  protected
    Real bodyToWorld[3,3];
  algorithm
    bodyToWorld := Quat.to_DCM(configuration[4:7]);
    observation := cat(1,command,velocity[4:6],-bodyToWorld[3,:],
      configuration[8:A.positions]-A.home,0.05*velocity[7:A.dofs],previousAction);
  end observe;

  partial function ControlStep "State and action for one control tick"
    input A.Geometry rig;
    input A.ReferenceInertia reference;
    input Real configuration[A.positions];
    input Real velocity[A.dofs];
    input Real acceleration[A.dofs];
    input Real action[A.hinges] "Normalized actuator target held through the control tick";
    output Real nextConfiguration[A.positions];
    output Real nextVelocity[A.dofs];
    output Real nextAcceleration[A.dofs];
    output Boolean converged;
  end ControlStep;

  function advance "Advance one control tick using Newton contact and damped force Euler"
    extends ControlStep;
  algorithm
    (nextConfiguration,nextVelocity,nextAcceleration,converged) :=
      RumPakStd.Entities.Microduck.FlatWalking.advanceWith(
        rig,reference,configuration,velocity,acceleration,action,
        function Rumoca.Collision.UnilateralSolver.newton(),
        function Rumoca.MultiBodyLie.Integration.dampedForceEulerVelocity());
  end advance;

  function advanceWith "Advance one control tick using the supplied contact and integration algorithms"
    extends ControlStep;
    input Rumoca.Collision.UnilateralSolver.Solve constraintSolver;
    input Rumoca.MultiBodyLie.Integration.VelocityStep velocitySolver;
  protected
    Real mass[A.dofs,A.dofs];
    Real bias[A.dofs];
    Real servo[A.dofs];
    Real damping[A.dofs];
    Real bodyPosition[A.bodies,3];
    Real bodyRotation[A.bodies,3,3];
    Real jointAxis[A.hinges,3];
    Real point[8,3];
    Real normal[8,3];
    Real gap[8];
    Integer body[8];
    Integer contactCount;
    Real soleForce[2];
    Boolean solved;
  algorithm
    nextConfiguration := configuration;
    nextVelocity := velocity;
    nextAcceleration := acceleration;
    converged := true;
    for substep in 1:physicsSubsteps loop
      (mass,bias,servo,bodyPosition,bodyRotation,jointAxis,damping) :=
        A.motionSystem(rig,nextConfiguration,nextVelocity,action,false,A.home,{0,0,-9.80665});
      (point,normal,gap,body,contactCount) :=
        Ground.groundSphereSamples(footBody,soleSamples,soleRadius,bodyPosition,bodyRotation);
      (nextConfiguration,nextVelocity,nextAcceleration,soleForce,solved) := ContactDynamics.advanceWith(
        point,normal,gap,body,contactCount,controlStep/physicsSubsteps,0.8,reference.body[:,1],
        zeros(A.dofs),reference.coordinate,false,nextConfiguration,nextVelocity,nextAcceleration,
        true,bodyPosition,bodyRotation,jointAxis,mass,damping,servo-bias,true,
        constraintSolver,velocitySolver);
      converged := converged and solved;
    end for;
  end advanceWith;

  function reward "Score command tracking, posture and action changes at the end of a control tick"
    input Real configuration[A.positions];
    input Real velocity[A.dofs];
    input Real command[3];
    input Real action[A.hinges];
    input Real previousAction[A.hinges];
    output Real score;
    output Boolean fallen;
  protected
    Real bodyToWorld[3,3];
    Real bodyVelocity[3];
    Real trackingError[3];
    Real uprightness;
    Real speedScore;
    Real yawScore;
    Real uprightScore;
    Real angularMotionPenalty;
    Real actionChangePenalty;
  algorithm
    bodyToWorld := Quat.to_DCM(configuration[4:7]);
    bodyVelocity := transpose(bodyToWorld)*velocity[1:3];
    trackingError := Tracking.error(bodyVelocity,velocity[4:6],command);
    uprightness := bodyToWorld[3,3];
    fallen := configuration[3] < spawnHeight/2 or uprightness < 0.6;
    speedScore := 2*exp(-sum(trackingError[1:2].^2)/0.1);
    yawScore := 2*exp(-trackingError[3]^2/0.5);
    uprightScore := 2*exp(-(1-uprightness)^2/0.05);
    angularMotionPenalty := 0.05*sum(velocity[4:5].^2);
    actionChangePenalty := 0.1*sum((action-previousAction).^2);
    score := controlStep*(speedScore+yawScore+uprightScore-angularMotionPenalty-actionChangePenalty)
      - (if fallen then 1 else 0);
  end reward;

  annotation(Documentation(info="<html>
<p>The task defines the sole sphere geometry, policy observations and rewards.
Use <code>observe</code> and <code>reward</code> to connect the task to a
controller. Call <code>advance</code> to use the default contact and integration
methods or pass your own methods to <code>advanceWith</code>. The action is
held for one 20 ms control tick.</p>
</html>"));
end FlatWalking;
