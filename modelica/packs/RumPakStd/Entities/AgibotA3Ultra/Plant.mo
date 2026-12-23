// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
partial model Plant "Continuous floating-base dynamics with coupled finger joints"
  import Quat = Rumoca.LieGroups.SO3.Quat;
  import Tree = Rumoca.MultiBodyLie.TreeInertia;
  import Coordinates = Rumoca.MultiBodyLie.AffineCoordinates;
  import Contact = Rumoca.Collision.PyramidalContact;
  import Branches = Rumoca.MultiBodyLie.KinematicBranches;

  parameter Geometry rig "Matching vendor geometry and coordinate mapping";
  final parameter Integer dofs = rig.joints + 6;
  final parameter Integer bodyCount = rig.bodies;
  parameter Real initialPosition[dofs+1] = rig.initialPosition;
  parameter Real initialVelocity[dofs] = zeros(dofs);
  parameter Boolean useCoupledContact = true annotation(Evaluate=true);
  parameter Boolean enableGeometryContact = true
    "Evaluate terrain and self-collision while retaining joint limits and drives"
    annotation(Evaluate=true);
  parameter Boolean useBranchKinematics = false
    "Evaluate independent root-to-leaf branches"
    annotation(Evaluate=true);
  parameter Integer kinematicBranchCount(min=0) = 0
    "Number of leaves in the branch kinematics layout" annotation(Evaluate=true);
  parameter Integer kinematicBranchWidth(min=0) = 0
    "Number of body slots per branch" annotation(Evaluate=true);
  parameter Real contactMargin(min=0,unit="m") = 0.003 "Activation distance for coupled contact";
  parameter Real contactStiffness(min=0,unit="N/m") = 20000 "Stiffness of the point penalty model";
  parameter Real contactDamping(min=0,unit="N.s/m") = 180;
  parameter Real friction(min=0) = 0.8;
  parameter Real slipSpeed(min=1e-6,unit="m/s") = 0.02;
  parameter Boolean useImplicitStep = false annotation(Evaluate=true);
  parameter Boolean deferFreeAcceleration = false
    "Evaluate the free solve only when the coupled drive solve needs its fallback"
    annotation(Evaluate=true);
  final parameter Integer driveCount = if useImplicitStep then rig.joints else 0;

  extends Rumoca.Simulation.Robotics.SurfaceContactInputs;
  input Integer contactOtherBody[contactCapacity] = fill(0,contactCapacity)
    "Zero for a static surface, or the opposing body of a self-contact";
  replaceable function solveInertia = Tree.solveChecked constrainedby Tree.SolveChecked
    "Selected sparse inertia solver";
  replaceable function queryScene = Rumoca.Simulation.Robotics.SurfaceContactQuery.useExternalInputs
    constrainedby Rumoca.Simulation.Robotics.SurfaceContactQuery.Query
    "Shared scene query for the coupled contact solve";

  input Real windENU[3](each unit="m/s")=zeros(3);
  parameter Real dragArea[3]={.68,.42,.19} "Estimated whole-body Cd A in the standing pose [m2]";
  parameter Real pressureCenter[3]={0,0,.24} "Estimated center above the pelvis [m]";
  output Real airLoad[6] "Air force in world axes and torque about the pelvis in body axes";
  input Real effort[dofs] = zeros(dofs)
    "World force, local base torque, and independent joint torques";
  input Real gravity[3](each unit="m/s2") = {0,0,-9.80665};
  input Real integrationStep(min=0,unit="s") = 0.005 "Step for the implicit velocity solve";
  input Real driveTarget[driveCount] = zeros(driveCount);
  input Real driveStiffness[driveCount] = zeros(driveCount);
  input Real driveDamping[driveCount] = zeros(driveCount);
  input Real driveLimit[driveCount] = zeros(driveCount);
  output Real position[dofs+1](start=initialPosition, each fixed=true)
    "World translation, body-to-world quaternion, and independent angles";
  output Real velocity[dofs](start=initialVelocity, each fixed=true);
  output Real acceleration[dofs];
  output Real bodyPosition[bodyCount,3];
  output Real bodyRotation[bodyCount,3,3];

protected
  Real commandedDriveTarget[driveCount] = driveTarget
    "Drive targets supplied by the host or by a controller in the same model";
  final parameter Integer fullDofs = bodyCount + 5;
  final parameter Integer bodyDepth[bodyCount] = if useBranchKinematics then
    Branches.depths(rig.parent) else zeros(bodyCount);
  final parameter Boolean leaf[bodyCount] = if useBranchKinematics then
    Branches.leaves(rig.parent) else fill(false,bodyCount);
  final parameter Integer branchPath[kinematicBranchCount,kinematicBranchWidth] =
    if useBranchKinematics then Branches.paths(rig.parent,bodyDepth,leaf,
      kinematicBranchCount,kinematicBranchWidth)
    else zeros(kinematicBranchCount,kinematicBranchWidth);
  final parameter Integer bodyBranch[bodyCount] = if useBranchKinematics then
    Branches.owners(branchPath,bodyCount) else zeros(bodyCount);
  final parameter Real jointMountQuaternion[bodyCount-1,4] = if useBranchKinematics then
    {Quat.from_DCM(rig.mount[i,:,:]) for i in 1:bodyCount-1} else zeros(bodyCount-1,4)
    "Unit mount rotations for branch kinematics";
  final parameter Integer parent[fullDofs] = Tree.coordinateParents(rig.parent);
  final parameter Integer rowStart[fullDofs+1] = Tree.rowStarts(parent);
  final parameter Integer row[rig.physicalEntries] = Tree.rowIndices(rowStart,rig.physicalEntries);
  final parameter Integer column[rig.physicalEntries] = Tree.columnIndices(
    parent, rig.physicalEntries, rowStart);
  final parameter Integer firstDof[bodyCount] = {if i == 1 then 1 else i+5 for i in 1:bodyCount};
  final parameter Integer dofCount[bodyCount] = {if i == 1 then 6 else 1 for i in 1:bodyCount};
  final parameter Integer hinge[bodyCount] = {i-1 for i in 1:bodyCount};
  Real jointPosition[bodyCount-1];
  Real jointAxis[bodyCount-1,3];
  Real fullVelocity[fullDofs];
  Real mass[rig.physicalEntries];
  Real bias[fullDofs];

  function contactEffort "Pull compliant terrain and scene forces back to the full coordinates"
    input Real speed[:];
    input Integer parent[:];
    input Integer firstDof[size(parent,1)];
    input Integer dofCount[size(parent,1)];
    input Integer hinge[size(parent,1)];
    input Real bodyPosition[size(parent,1),3];
    input Real bodyRotation[size(parent,1),3,3];
    input Real axis[size(parent,1)-1,3];
    input Real points[:,3];
    input Real normals[size(points,1),3];
    input Real gaps[size(points,1)];
    input Integer bodies[size(points,1)];
    input Integer count;
    input Real stiffness;
    input Real damping;
    input Real friction;
    input Real slipSpeed;
    output Real force[size(speed,1)];
  protected
    Real linear[3,size(speed,1)];
    Real angular[3,size(speed,1)];
    Real normal[3];
    Real pointSpeed[3];
    Real tangentSpeed[3];
    Real normalSpeed;
    Real normalForce;
  algorithm
    force := zeros(size(speed,1));
    for i in 1:size(points,1) loop
      if i > count then
        break;
      end if;
      if gaps[i] <= 0 then
        normal := normals[i,:];
        (linear, angular) := Contact.pointJacobians(bodies[i], size(speed,1),
          parent, firstDof, dofCount, hinge, bodyPosition, bodyRotation, bodyPosition[2:end,:],
          axis, points[i,:]);
        pointSpeed := linear*speed;
        normalSpeed := normal*pointSpeed;
        tangentSpeed := pointSpeed-normalSpeed*normal;
        normalForce := max(0,-stiffness*gaps[i]-damping*normalSpeed);
        force := force + transpose(linear)*(normalForce*normal
          - friction*normalForce*tangentSpeed/sqrt(tangentSpeed*tangentSpeed+slipSpeed^2));
      end if;
    end for;
  end contactEffort;

  Real fullEffort[fullDofs];
  Real reducedEffort[dofs];
  Real packed[rig.entries];
  Real effectiveMass[rig.entries];
  final parameter Real projectedDamping[dofs] = {sum(if rig.coordinate[j] == i
    then rig.damping[j-6]*rig.multiplier[j]^2 else 0 for j in 7:fullDofs) for i in 1:dofs};
  Real freeAcceleration[dofs];
initial equation
  assert(Coordinates.validPackedProjection(row,column,rig.coordinate,rig.rowStart,rig.column,rig.targetSlot,rig.multiplicity),
    "Reduced inertia mapping does not preserve the physical ancestry pattern");

equation
  der(position) = cat(1, velocity[1:3], Quat.kinematics(position[4:7],velocity[4:6]), velocity[7:dofs]);
  der(velocity) = acceleration;
  fullVelocity = {rig.multiplier[i]*velocity[rig.coordinate[i]] for i in 1:fullDofs};
  jointPosition = {rig.multiplier[i+6]*position[rig.coordinate[i+6]+1] + rig.angleOffset[i]
    for i in 1:bodyCount-1};
  if useBranchKinematics then
    (bodyPosition, bodyRotation) = Branches.pose(branchPath,bodyDepth,bodyBranch,rig.offset,
      {Quat.product(jointMountQuaternion[i,:],Quat.exp_map(rig.axis[i,:]*jointPosition[i]))
        for i in 1:bodyCount-1},position[1:3],Quat.normalize(position[4:7]));
  else
    (bodyPosition, bodyRotation) = Rumoca.MultiBodyLie.Math.revoluteTreePose(
      rig.parent, rig.offset, rig.mount, rig.axis, jointPosition, position[1:3],
      Quat.to_DCM(Quat.normalize(position[4:7])));
  end if;
  jointAxis = {bodyRotation[i+1,:,:]*rig.axis[i,:] for i in 1:bodyCount-1};
  (mass,bias) = Rumoca.MultiBodyLie.CenterOfMassFrame.packedMassAndBias(
    rig.parent, bodyPosition, bodyRotation, jointAxis, rig.inertia, rig.armature, fullVelocity,
    gravity, row, column);
  fullEffort = (if useCoupledContact or not enableGeometryContact then zeros(fullDofs) else contactEffort(fullVelocity, rig.parent, firstDof, dofCount, hinge,
    bodyPosition, bodyRotation, jointAxis, contactPoint, contactNormal, contactGap,
    contactBody, activeContacts, contactStiffness, contactDamping, friction, slipSpeed))
    - bias - cat(1,zeros(6),rig.damping .* fullVelocity[7:fullDofs]);
  (packed,reducedEffort) = Coordinates.projectPackedDynamics(
    mass, fullEffort, row, column, rig.coordinate, rig.multiplier, rig.targetSlot, rig.multiplicity,
    dofs, rig.entries);
  airLoad = Rumoca.RigidBody.Aerodynamics.baseLoad(windENU,velocity[1:3],bodyRotation[1,:,:],
    velocity[4:6],pressureCenter,dragArea);
  effectiveMass = if useImplicitStep then Rumoca.MultiBodyLie.Integration.packedEffectiveInertia(
    packed,rig.rowStart,projectedDamping,integrationStep) else packed;
  freeAcceleration = if useCoupledContact and deferFreeAcceleration then zeros(dofs)
    else solveInertia(effectiveMass,effort+reducedEffort+cat(1,airLoad,zeros(dofs-6)),rig.rowStart,rig.column);
  acceleration = if useCoupledContact then ContactDynamics.acceleration(
    effectiveMass,freeAcceleration,rig.rowStart,rig.column,Tree.rowIndices(rig.rowStart,rig.entries),
    rig.coordinate,rig.multiplier,rig.parent,firstDof,dofCount,hinge,bodyPosition,bodyRotation,
    jointAxis,velocity,contactPoint,contactNormal,contactGap,contactBody,contactOtherBody,activeContacts,
    friction,contactMargin,position[8:dofs+1],rig.jointRange,
    if useImplicitStep then integrationStep else 0,driveLimit,commandedDriveTarget,driveStiffness,driveDamping,rig.selfColliders,
    effort+reducedEffort,function queryScene(),enableGeometryContact,
    freeAvailable=not deferFreeAcceleration,solveFree=function solveInertia())
    else freeAcceleration;

  annotation(Documentation(info="<html><p>The root and independent joint coordinates
remain continuous. Mimic joints use the affine URDF mapping for pose and motion,
with generalized forces and inertia projected into independent coordinates.
The world provides contact witnesses. The default bilateral tree dynamics
and unilateral friction pyramids share the same reduced inertia. Connect a separate controller to <code>effort</code>.</p></html>"));
end Plant;
