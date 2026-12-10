// SPDX-License-Identifier: Apache-2.0
within Rumoca.Systems.Humanoid.Microduck;
package ArticulatedMechanics "Reduced-coordinate mechanics of the 15-hinge MicroDuck"
  import Tree = Rumoca.MultiBodyLie.Math;
  import Frames = Rumoca.MultiBodyLie.Frames;
  import Integrator = Rumoca.MultiBodyLie.Integration;
  import Inertia = Rumoca.MultiBodyLie.TreeInertia;
  import Quat = Rumoca.LieGroups.SO3.Quat;
  import Contact = Rumoca.Collision.PyramidalContact;

  constant Integer hinges = 15;
  constant Integer bodies = hinges + 1;
  constant Integer dofs = 6 + hinges;
  constant Integer positions = dofs + 1;
  constant Integer headBody = 10;
  constant Integer jawJoint = 10;
  constant Integer jawBody = jawJoint + 1;
  constant Integer parent[bodies] = {0,1,2,3,4,5,1,7,8,9,10,1,12,13,14,15};
  constant Integer inertiaEntries = 156 "Six floating coordinates and three five-hinge ancestor chains";
  constant Integer inertiaParent[dofs] = Inertia.coordinateParents(parent);
  constant Integer inertiaRowStart[dofs+1] = Inertia.rowStarts(inertiaParent);
  constant Integer inertiaColumn[inertiaEntries] = Inertia.columnIndices(inertiaParent,inertiaEntries,inertiaRowStart);
  constant Integer viewerBody[15] = {1,2,3,4,5,6,7,8,9,10,12,13,14,15,16};
  constant Integer firstDof[bodies] = {1,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21};
  constant Integer dofCount[bodies] = {6,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1};
  constant Integer bodyJoint[bodies] = {0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15};
  constant Real home[hinges] = {0,-0.0873,-0.4579,-0.0049,0.453,0.3491,0.3491,0,0,0,0,0.0873,0.4579,0.0049,-0.453};
  constant Real minimum[hinges] = {-0.4363323129985824,-0.3839724354386992,-1.570796326794949,
    -1.5707963267948983,-1.5707963267949063,-1.5707963267948974,-1.5707963267948966,
    -2.9670597283903613,-0.43633231299858327,0,-0.523598775598297,-0.3839724354387507,
    -1.57079632679494,-1.5707963267949339,-1.5707963267949028};
  constant Real maximum[hinges] = {0.5235987755982988,0.38397243543880577,1.5707963267948442,
    1.5707963267948948,1.5707963267948868,1.0471975511965967,1.5707963267948966,
    2.9670597283903595,0.4363323129985815,0.6108652381980153,0.43633231299858416,0.38397243543875426,
    1.570796326794853,1.5707963267948593,1.5707963267948903};
  constant Real closedAction[hinges] = {0,0,0,0,0,0,0,0,0,-1,0,0,0,0,0};
  constant Real pollenDryFriction(unit="N.m") = 0.0048
    "Friction loss of the pinned Pollen chosen_actuator joints";
  constant Real jawDisplayOffset(unit="rad") = -0.08726646259971647;
  constant Real beakInHead[3](each unit="m") = {0.0135,0.0224086,-0.0983}
    "Legacy rope grasp point on the upper beak";

  record Geometry "Body-frame mass properties and joint geometry for one hardware configuration"
    Real jawLength(unit="m");
    Real mountPosition[hinges,3];
    Real mountRotation[hinges,3,3];
    Real axis[hinges,3];
    Real armature[hinges];
    Real spatialInertia[bodies,6,6] "Rigid-link spatial inertia about each link origin, expressed in its own frame";
  end Geometry;

  function geometry "Build the calibrated plant from the authored rigid-body and joint data"
    input Real upperLegLength(unit="m") = 0.042190056700720374;
    input Real lowerLegLength(unit="m") = 0.04939635614091388;
    input Real hipWidth(unit="m") = 0.035;
    input Real jawMass(unit="kg") = 0.005;
    input Real jawLength(unit="m") = 0.03;
    output Geometry value;
  protected
    Real upperScale;
    Real lowerScale;
    Real scale[bodies];
    Real mass[bodies];
    Real centre[bodies,3];
    Real inertia[bodies,6];
    Real x[hinges,3];
    Real y[hinges,3];
    Real jawToHead[3,3];
    Real jawInertia[3];
    Mechanics.MassProperties head;
  algorithm
    // Original MicroduckComponents body frames, in native joint order (including jaw).
    upperScale := upperLegLength / 0.042190056700720374;
    lowerScale := lowerLegLength / 0.04939635614091388;
    assert(upperScale >= 0.7 and upperScale <= 1.3 and lowerScale >= 0.7 and lowerScale <= 1.3,
      "MicroDuck leg design is outside the original bounds");
    assert(hipWidth >= 0.025 and hipWidth <= 0.06, "MicroDuck hip width is outside the original bounds");
    assert(jawMass > 0 and jawLength > 0, "Expected a physical MicroDuck jaw");
    value.jawLength := jawLength;
    scale := {1,1,1,upperScale,lowerScale,1,1,1,1,1,1,1,1,upperScale,lowerScale,1};
    jawToHead := Quat.to_DCM(Quat.normalize({0.704015,0,0.710185,0}));
    jawInertia := jawMass * {0.025^2 + 0.012^2, jawLength^2 + 0.012^2, jawLength^2 + 0.025^2} / 12;
    head := Mechanics.splitHead(0.188766, {0.00460523,0.00120047,-0.0324761},
      {0.000320812,0.0002541,0.000149882,-6.32289e-7,6.57154e-6,4.18475e-6},
      jawMass, {-0.00809334,0,-0.0777383} - jawToHead * {jawLength / 2,0,0},
      jawToHead, diagonal(jawInertia));
    mass := {0.199224,0.0230406,0.00618934,0.0482067,0.0215844,0.0300246,0.0368414,0.00572,
      0.0486,head.m,jawMass,0.0230406,0.00618934,0.0482067,0.0215844,0.0300251};
    centre := {{-0.0226332,-2.70828e-5,0.00280064},{-8.8e-11,0.00099414,0.0168917},
      {0.014815,1.6179e-8,-0.00829992},{0.006766,0.0228838,0.0134531},
      {-1.52e-10,0.0318937,-0.00953505},{-0.00615738,-0.0137483,-0.0156586},
      {0,-0.025,0.0141665},{-6.533e-9,0.0116641,-0.0145},{-0.000166657,-0.00500964,0.0178065},
      head.c,{jawLength / 2,0,0},{-8.8e-11,0.00099414,0.0168917},{0.014815,1.6212e-8,-0.00829992},
      {-0.006766,0.0228838,0.0134531},{-0.0318937,-1.52e-10,-0.00953505},{0.00615539,-0.0137482,-0.0156566}};
    // xx, yy, zz, xy, xz, yz about each link's own center of mass.
    inertia := {
      {0.000123975,0.000145931,0.000115351,7.1651e-8,-2.06915e-5,1.32429e-7},
      {4.1964e-6,3.41752e-6,2.3265e-6,0,0,-5.0881e-8},
      {8.60626e-7,1.15753e-6,6.51588e-7,1e-12,3.89882e-7,-1e-12},
      {1.68753e-5,1.03691e-5,1.98269e-5,-4.41852e-6,2.27982e-7,3.89298e-7},
      {5.25056e-6,2.15507e-6,4.33925e-6,-1e-12,0,7.65005e-7},
      {5.91525e-6,1.11534e-5,7.74015e-6,-2.0535e-7,8.2152e-8,5.6714e-8},
      {1.72925e-5,3.12694e-6,1.63707e-5,0,0,0},
      {1.09186e-6,9.66855e-7,5.12111e-7,0,0,0},
      {6.97903e-6,8.10293e-6,9.57884e-6,3.21657e-7,-3.4797e-8,3.4295e-7},
      {head.I[1,1],head.I[2,2],head.I[3,3],head.I[1,2],head.I[1,3],head.I[2,3]},
      {jawInertia[1],jawInertia[2],jawInertia[3],0,0,0},
      {4.1964e-6,3.41752e-6,2.3265e-6,0,0,-5.0881e-8},
      {8.60626e-7,1.15753e-6,6.51588e-7,1e-12,3.89882e-7,-1e-12},
      {1.68753e-5,1.03691e-5,1.98269e-5,4.41852e-6,-2.27982e-7,3.89298e-7},
      {2.15507e-6,5.25056e-6,4.33925e-6,1e-12,-7.65005e-7,0},
      {5.91534e-6,1.11534e-5,7.74016e-6,2.04877e-7,-8.247e-8,5.7017e-8}};
    for i in 1:bodies loop
      value.spatialInertia[i,:,:] := Tree.spatialInertia(mass[i] * scale[i]^3,
        centre[i,:] * scale[i], Mechanics.tensor(inertia[i,:] * scale[i]^5));
    end for;

    value.mountPosition := {{0.006,hipWidth / 2,-0.005},{0,0.0165,0.0125},{0.025,0,-0.0185},
      {0.022,0.0357771,-0.004} * upperScale,{0,0.042,-0.026} * lowerScale,
      {0.026,0.0145,0.0324215},{0,-0.05,0},{0,0.0186931,-0.0145},{-0.0179,0,0.0145},
      {-0.00809334,0,-0.0777383} - jawToHead * {jawLength,0,0},
      {0.006,-hipWidth / 2,-0.005},{0,0.0165,0.0125},{0.025,0,-0.0185},
      {-0.022,0.0357771,-0.004} * upperScale,{-0.042,0,-0.026} * lowerScale};
    x := {{0,1,0},{1,0,0},{0,-1,0},{0,1,0},{1,0,0},{-1,0,0},{1,0,0},{-1,0,0},{0,0,1},
      {-0.00872561527001331,0,-0.9999619310944591},{0,1,0},{-1,0,0},{0,-1,0},{1,0,0},{0,1,0}};
    y := {{1,0,0},{0,0,-1},{0,0,-1},{1,0,0},{0,-1,0},{0,0,-1},{0,-1,0},{0,0,1},{0,1,0},
      {0,1,0},{1,0,0},{0,0,1},{0,0,-1},{0,-1,0},{1,0,0}};
    for i in 1:hinges loop
      value.mountRotation[i,:,:] := transpose(Frames.from_nxyT(x[i,:], y[i,:]));
      value.axis[i,:] := if i == jawJoint then {0,1,0} else {0,0,1};
    end for;
    value.armature := fill(0.0018, hinges);
  end geometry;

  function positionActuatorTorque "One joint of the browser MJCF position actuator: limited proportional torque less friction"
    input Real target(unit="rad") "Commanded angle, clamped to +-10 rad";
    input Real position(unit="rad");
    input Real velocity(unit="rad/s");
    input Real kp(unit="N.m/rad");
    input Real torqueLimit(unit="N.m");
    input Real dryFriction(unit="N.m") "Coulomb friction, smoothed over frictionSpeed";
    input Real frictionSpeed(unit="rad/s");
    input Real viscous(unit="N.m.s/rad");
    output Real torque(unit="N.m");
  algorithm
    torque := max(-torqueLimit, min(torqueLimit, kp * (max(-10, min(10, target)) - position)))
      - (dryFriction * tanh(velocity / frictionSpeed) + viscous * velocity);
  end positionActuatorTorque;

  function servoEffort "Position servos, passive joint friction and unilateral end stops"
    input Real armature[hinges];
    input Real position[hinges] "Native hinge angles";
    input Real velocity[hinges];
    input Real action[hinges];
    input Boolean usePolicyPosition;
    input Real policyPosition[hinges] "Native hinge targets from the external policy";
    input Boolean smoothDryFriction = true "Apply the continuous friction approximation in the servo";
    input Boolean penaltyStops = true "Disable when joint limits are enforced by constraint rows";
    output Real target[hinges] "Native targets before control limits and the viewer offset";
    output Real motorTorque[hinges] "Motor and passive friction, measured before end-stop reaction";
    output Real effort[hinges] "Total generalized joint torque";
    output Real damping[hinges] "Local linear damping for the implicit velocity increment";
  protected
    constant Real kp(unit="N.m/rad") = 0.55;
    constant Real viscous(unit="N.m.s/rad") = 0.053;
    constant Real frictionSpeed(unit="rad/s") = 0.005;
    constant Real torqueLimit(unit="N.m") = 0.96;
    constant Real stopStiffness(unit="N.m/rad") = 100;
    constant Real stopDamping(unit="N.m.s/rad") = 0.9;
    Real centre;
    Real stop;
  algorithm
    for i in 1:hinges loop
      centre := if i == jawJoint then maximum[i] / 2 else home[i];
      target[i] := if usePolicyPosition and i <> jawJoint then policyPosition[i] else
        max(minimum[i], min(maximum[i], centre + 0.5 * (maximum[i] - minimum[i]) * max(-1, min(1, action[i]))));
      motorTorque[i] := positionActuatorTorque(target[i], position[i], velocity[i], kp, torqueLimit,
        if smoothDryFriction and i <> jawJoint then pollenDryFriction else 0, frictionSpeed, viscous);
      stop := if not penaltyStops or armature[i] <= 0 then 0 else
        if position[i] > maximum[i] then -max(0, stopStiffness * (position[i] - maximum[i]) + stopDamping * velocity[i]) else
        if position[i] < minimum[i] then max(0, stopStiffness * (minimum[i] - position[i]) - stopDamping * velocity[i]) else 0;
      effort[i] := motorTorque[i] + stop;
      damping[i] := viscous + (if stop <> 0 then stopDamping else 0);
    end for;
  end servoEffort;

  function pose "World-space frames of all 16 rigid bodies, including the moving jaw"
    input Geometry rig;
    input Real position[positions] "World trunk position, scalar-first trunk quaternion, then 15 native hinge angles";
    output Real bodyPosition[bodies,3];
    output Real bodyRotation[bodies,3,3];
    output Real jointAxis[hinges,3];
  algorithm
    (bodyPosition,bodyRotation,jointAxis) := poseWithRotations(rig,position,
      {Tree.axisRotation(rig.axis[i,:], position[7+i]) for i in 1:hinges});
  end pose;

  function poseWithRotations "Evaluate body frames using hinge rotations shared with dynamics"
    input Geometry rig;
    input Real position[positions];
    input Real jointRotations[hinges,3,3];
    output Real bodyPosition[bodies,3];
    output Real bodyRotation[bodies,3,3];
    output Real jointAxis[hinges,3];
  algorithm
    (bodyPosition, bodyRotation) := Tree.revoluteTreePose(parent, rig.mountPosition, rig.mountRotation,
      rig.axis, position[8:positions], position[1:3], Quat.to_DCM(position[4:7]), jointRotations);
    for i in 1:hinges loop
      jointAxis[i,:] := bodyRotation[i+1,:,:] * rig.axis[i,:];
    end for;
  end poseWithRotations;

  function motion "Free acceleration and collision frames in world-linear, local-angular, then hinge coordinates"
    input Geometry rig;
    input Real position[positions];
    input Real velocity[dofs];
    input Real action[hinges];
    input Boolean usePolicyPosition;
    input Real policyPosition[hinges];
    input Real gravity[3] = {0,0,-9.80665};
    input Real externalEffort[dofs] = zeros(dofs) "Generalized external forces, before unilateral contact";
    output Real mass[dofs,dofs];
    output Real bias[dofs];
    output Real freeAcceleration[dofs];
    output Real bodyPosition[bodies,3];
    output Real bodyRotation[bodies,3,3];
    output Real jointAxis[hinges,3];
    output Real jointDamping[dofs] "Diagonal damping in the integrator's generalized velocity basis";
  protected
    Real servo[dofs];
  algorithm
    (mass,bias,servo,bodyPosition,bodyRotation,jointAxis,jointDamping) :=
      motionSystem(rig,position,velocity,action,usePolicyPosition,policyPosition,gravity);
    freeAcceleration := Tree.solveSPD(mass, servo + externalEffort - bias);
  end motion;

  function motionSystem "Assemble inertia, bias and actuation before state-dependent world loads"
    input Geometry rig;
    input Real position[positions];
    input Real velocity[dofs];
    input Real action[hinges];
    input Boolean usePolicyPosition;
    input Real policyPosition[hinges];
    input Real gravity[3];
    input Boolean smoothDryFriction = true;
    input Boolean penaltyStops = true;
    output Real mass[dofs,dofs];
    output Real bias[dofs];
    output Real servo[dofs] "Servo efforts in the generalized basis";
    output Real bodyPosition[bodies,3];
    output Real bodyRotation[bodies,3,3];
    output Real jointAxis[hinges,3];
    output Real jointDamping[dofs];
  protected
    Real worldToRoot[3,3];
    Real localVelocity[dofs];
    Real localMass[dofs,dofs];
    Real localBias[dofs];
    Real rightMass[dofs,dofs];
    Real correctedBias[dofs];
    Real jointRotations[hinges,3,3];
    Real effort[hinges];
    Real damping[hinges];
  algorithm
    jointRotations := {Tree.axisRotation(rig.axis[i,:], position[7+i]) for i in 1:hinges};
    (bodyPosition, bodyRotation, jointAxis) := poseWithRotations(rig, position, jointRotations);
    worldToRoot := transpose(bodyRotation[1,:,:]);
    localVelocity := cat(1, velocity[4:6], worldToRoot * velocity[1:3], velocity[7:dofs]);
    (localMass, localBias) := Tree.floatingTreeMassBias(parent, rig.mountPosition,
      rig.mountRotation, rig.axis, position[8:positions], localVelocity, rig.spatialInertia,
      rig.armature, worldToRoot * gravity, true, jointRotations);
    rightMass := cat(2, localMass[:,4:6] * worldToRoot, localMass[:,1:3], localMass[:,7:dofs]);
    mass := cat(1, bodyRotation[1,:,:] * rightMass[4:6,:], rightMass[1:3,:], rightMass[7:dofs,:]);
    // Account for the time derivative of world-linear coordinates rotating into the trunk frame.
    correctedBias := localBias - localMass[:,4:6] * cross(localVelocity[1:3], localVelocity[4:6]);
    bias := cat(1, bodyRotation[1,:,:] * correctedBias[4:6], correctedBias[1:3], correctedBias[7:dofs]);
    (,,effort,damping) := servoEffort(rig.armature, position[8:positions], velocity[7:dofs],
      action, usePolicyPosition, policyPosition, smoothDryFriction, penaltyStops);
    servo := cat(1, zeros(6), effort);
    jointDamping := cat(1, zeros(6), damping);
  end motionSystem;

  record ReferenceInertia
    Real body[bodies,2];
    Real coordinate[dofs];
  end ReferenceInertia;

  function referenceInertia "Compute fixed constraint weights from the rig at zero joint angles"
    input Geometry rig;
    output ReferenceInertia weights;
  protected
    Real mass[dofs,dofs];
    Real bodyPosition[bodies,3];
    Real bodyRotation[bodies,3,3];
    Real jointAxis[hinges,3];
    Real worldCom[bodies,3];
    Real lower[inertiaEntries];
    Real inverseDiagonal[dofs];
    Boolean ok;
    Real inverseMass[dofs,dofs];
    Real unit[dofs];
  algorithm
    (mass,,,bodyPosition,bodyRotation,jointAxis,) := motionSystem(rig,
      cat(1,zeros(3),{1.0,0,0,0},zeros(hinges)),zeros(dofs),closedAction,true,home,zeros(3));
    for i in 1:bodies loop
      worldCom[i,:] := bodyPosition[i,:] + bodyRotation[i,:,:] *
        ({rig.spatialInertia[i,3,5],rig.spatialInertia[i,1,6],rig.spatialInertia[i,2,4]}/rig.spatialInertia[i,4,4]);
    end for;
    (lower,inverseDiagonal,ok) := Inertia.factor(Inertia.packLower(mass,inertiaRowStart,inertiaColumn),
      inertiaRowStart,inertiaColumn);
    assert(ok,"Reference configuration needs positive-definite inertia");
    for i in 1:dofs loop
      unit := {if k == i then 1.0 else 0.0 for k in 1:dofs};
      inverseMass[:,i] := Inertia.solveFactored(lower,unit,inverseDiagonal,inertiaRowStart,inertiaColumn);
    end for;
    (weights.body,weights.coordinate) := Contact.restInverseWeights(inverseMass,parent,firstDof,dofCount,
      bodyJoint,bodyPosition,bodyRotation,worldCom,bodyPosition[2:bodies,:],jointAxis);
  end referenceInertia;

  function beakPoints "Upper grasp point and independent lower jaw tip, both in world coordinates"
    input Geometry rig;
    input Real bodyPosition[bodies,3];
    input Real bodyRotation[bodies,3,3];
    output Real upper[3];
    output Real lower[3];
  algorithm
    upper := bodyPosition[headBody,:] + bodyRotation[headBody,:,:] * beakInHead;
    lower := bodyPosition[jawBody,:] + bodyRotation[jawBody,:,:] * {rig.jawLength,0,0};
  end beakPoints;

  function pointWrench "Project a world-space load into the free root and the joints that carry it"
    input Integer body;
    input Real bodyPosition[bodies,3];
    input Real bodyRotation[bodies,3,3];
    input Real jointAxis[hinges,3];
    input Real point[3];
    input Real force[3];
    input Real torque[3] = zeros(3) "Applied couple at the point, in world coordinates";
    output Real effort[dofs];
  protected
    Real linear[3,dofs];
    Real angular[3,dofs];
  algorithm
    (linear, angular) := Contact.pointJacobians(body, dofs, parent, firstDof, dofCount, bodyJoint,
      bodyPosition, bodyRotation, bodyPosition[2:bodies,:], jointAxis, point);
    effort := transpose(linear) * force + transpose(angular) * torque;
  end pointWrench;

  partial function StateStep "Advance a floating rigid tree from its solved acceleration"
    input Real mass[dofs,dofs];
    input Real position[positions];
    input Real velocity[dofs];
    input Real acceleration[dofs];
    input Real jointDamping[dofs];
    input Real step(unit="s");
    input Boolean useSparseInertia = false;
    input Real packedMass[inertiaEntries] = zeros(inertiaEntries);
    output Real positionNext[positions];
    output Real velocityNext[dofs];
  end StateStep;

  function integrate "Advance the quaternion and all hinge states with the solved contact acceleration"
    extends StateStep;
  algorithm
    (positionNext,velocityNext) := Integrator.dampedFloatingEuler(
      mass,position,velocity,mass*acceleration,jointDamping,step,
      useSparseInertia,packedMass,inertiaRowStart,inertiaColumn);
  end integrate;

  function integrateWith "Advance a floating rigid tree from its solved acceleration using supplied solvers"
    extends StateStep;
    input Integrator.VelocityStep velocitySolver;
    input Real force[dofs];
  algorithm
    velocityNext := velocitySolver(dofs,size(packedMass,1),mass,packedMass,inertiaRowStart,inertiaColumn,
      velocity,acceleration,force,jointDamping,step,useSparseInertia);
    positionNext := Integrator.floatingPositionStep(position,velocityNext,step);
  end integrateWith;
end ArticulatedMechanics;
