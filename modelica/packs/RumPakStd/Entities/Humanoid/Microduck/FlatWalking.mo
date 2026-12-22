// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.Humanoid.Microduck;
package FlatWalking "Flat-ground velocity tracking for the native MicroDuck trainer"
  import A = RumPakStd.Entities.Humanoid.Microduck.ArticulatedMechanics;
  import Quat = Rumoca.LieGroups.SO3.Quat;

  constant Integer observations = 9 + 3*RumPakStd.Entities.Humanoid.Microduck.ArticulatedMechanics.hinges;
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

  function advance "Advance a 50 Hz control tick using four articulated contact solves"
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
    Real centre[3];
    Real soleForce[2];
    Boolean solved;
  algorithm
    nextConfiguration := configuration;
    nextVelocity := velocity;
    nextAcceleration := acceleration;
    converged := true;
    normal := {{0.0,0.0,1.0} for i in 1:8};
    for substep in 1:4 loop
      (mass,bias,servo,bodyPosition,bodyRotation,jointAxis,damping) :=
        A.motionSystem(rig,nextConfiguration,nextVelocity,action,false,A.home,{0,0,-9.80665});
      point := zeros(8,3);
      gap := zeros(8);
      body := fill(1,8);
      contactCount := 0;
      for foot in 1:2 loop
        for corner in 1:4 loop
          centre := bodyPosition[footBody[foot],:] +
            bodyRotation[footBody[foot],:,:]*(soleOffset+soleToBody[foot,:,:]*soleCorners[corner,:]);
          if centre[3] < soleRadius then
            contactCount := contactCount + 1;
            gap[contactCount] := centre[3]-soleRadius;
            point[contactCount,:] := {centre[1],centre[2],0.5*gap[contactCount]};
            body[contactCount] := footBody[foot];
          end if;
        end for;
      end for;
      (nextConfiguration,nextVelocity,nextAcceleration,soleForce,solved) := ContactDynamics.advanceWith(
        point,normal,gap,body,contactCount,controlStep/4,0.8,reference.body[:,1],
        zeros(A.dofs),reference.coordinate,false,nextConfiguration,nextVelocity,nextAcceleration,
        true,bodyPosition,bodyRotation,jointAxis,mass,damping,servo-bias,true,
        function Rumoca.Collision.UnilateralSolver.newton(),
        function Rumoca.MultiBodyLie.Integration.dampedForceEulerVelocity());
      converged := converged and solved;
    end for;
  end advance;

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
    Real linear[3];
    Real up;
  algorithm
    bodyToWorld := Quat.to_DCM(configuration[4:7]);
    linear := transpose(bodyToWorld)*velocity[1:3];
    up := bodyToWorld[3,3];
    fallen := configuration[3] < spawnHeight/2 or up < 0.6;
    score := controlStep*(2*exp(-sum((linear[1:2]-command[1:2]).^2)/0.1)
      +2*exp(-(velocity[6]-command[3])^2/0.5)
      +2*exp(-(1-up)^2/0.05)
      -0.05*sum(velocity[4:5].^2)
      -0.1*sum((action-previousAction).^2)) - (if fallen then 1 else 0);
  end reward;
end FlatWalking;
