// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Worlds.Outdoor.Ocean;
model MicroDuckBoardwalkPlant "Fifteen-hinge MicroDuck with finite boardwalk collision and clocked contact dynamics"
  import A = RumPakStd.Entities.Humanoid.Microduck.ArticulatedMechanics;
  import Deck = RumPakStd.Worlds.Outdoor.Ocean.Boardwalk;
  import ContactDynamics = RumPakStd.Entities.Humanoid.Microduck.ContactDynamics;
  import Surface = Rumoca.Collision.TriangulatedDeck;
  import Solid = Rumoca.Collision.SolidConvexDeck;
  import Loads = RumPakStd.Worlds.Outdoor.Ocean.MicroDuckLoads;

  extends RumPakStd.Entities.Humanoid.Microduck.PartialArticulatedPlant(
    physicsStepsPerTick=4, initialPosition=cat(1,Deck.origin + {0.12,0,0.11812345278128612},{1,0,0,0},A.home));
  parameter Integer meshCount(min=1) = 10;
  parameter Integer vertexCount(min=4) = 6160;
  parameter Integer edgeCount(min=6) = 36840;
  parameter Real vertices[vertexCount,3] = zeros(vertexCount,3);
  parameter Real edgeStart[vertexCount+1] = fill(1.0, vertexCount+1);
  parameter Real neighbor[edgeCount] = fill(1.0, edgeCount);
  parameter Integer firstVertex[meshCount] = fill(1,meshCount);
  parameter Integer bodyIndex[meshCount] = fill(1,meshCount) "Hull owner in the native 16-body tree";
  parameter Real meshMount[meshCount,3] = zeros(meshCount,3);
  parameter Real meshOrientation[meshCount,4] = {{1,0,0,0} for i in 1:meshCount};
  parameter Real meshRadius[meshCount] = zeros(meshCount);
  parameter Boolean useSolidPlankContacts=false annotation(Evaluate=true);
  Solid.Deck solidDeck(final count=if useSolidPlankContacts then 196 else 1);
  Solid.Robot solidRobot(
    final meshCount=if useSolidPlankContacts then 10 else 1,
    final vertexCount=if useSolidPlankContacts then 6256 else 1,
    final faceCount=if useSolidPlankContacts then 10986 else 1,
    final indexCount=if useSolidPlankContacts then 34370 else 1);
  parameter Real boardwalkOrigin[3] = Deck.origin "Deck frame origin in plant ENU";
  parameter Real margin(min=0,unit="m") = 0;
  input Real gripActive = 0 "Rope load is enabled above 0.5";
  input Real gripTarget[3] = zeros(3) "Rope grip point in plant ENU";
  input Real gripVelocity[3] = zeros(3) "Grip-point velocity in plant ENU";
  input Real waterHeight = -1000 "Local water surface elevation in plant ENU";
  input Real windENU[3]=zeros(3) "Local air velocity in plant axes [m/s]";
  input Real waterVelocity[3] = zeros(3) "Local current in plant ENU";

protected
  function tick "Advance the articulated tree and finite contact solver together at each physics substep"
    input Real step(unit="s");
    input Integer substeps;
    input A.Geometry rig;
    input Real vertices[:,3];
    input Real edgeStart[size(vertices,1)+1];
    input Real neighbor[:];
    input Integer firstVertex[:];
    input Integer owner[size(firstVertex,1)];
    input Real meshMount[size(firstVertex,1),3];
    input Real meshOrientation[size(firstVertex,1),4];
    input Real meshRadius[size(firstVertex,1)];
    input Real origin[3];
    input Boolean useSolidPlankContacts;
    input Solid.Deck solidDeck;
    input Solid.Robot solidRobot;
    input Real margin;
    input Real frictionCoefficient;
    input Real bodyInverseWeight[A.bodies];
    input Boolean useConstraintDryFriction;
    input Boolean useConstraintJointLimits;
    input Real jointDryFriction[A.dofs];
    input Real jointInverseWeight[A.dofs];
    input Real q[A.positions];
    input Real v[A.dofs];
    input Real warm[A.dofs];
    input Boolean useWarmStart;
    input Real action[A.hinges];
    input Boolean usePolicyPosition;
    input Real policyPosition[A.hinges];
    input Real gravity[3];
    input Real gripActive;
    input Real gripTarget[3];
    input Real gripVelocity[3];
    input Real waterHeight;
    input Real waterVelocity[3], windENU[3];
    input Real externalEffort[A.dofs];
    input Boolean useSparseInertia;
    input Rumoca.Collision.UnilateralSolver.Solve constraintSolver;
    input Rumoca.MultiBodyLie.Integration.VelocityStep velocitySolver;
    output Real position[A.positions];
    output Real velocity[A.dofs];
    output Real acceleration[A.dofs];
    output Integer contactCount;
    output Real soleForce[2];
    output Boolean converged;
  protected
    Real mass[A.dofs,A.dofs];
    Real bias[A.dofs];
    Real servo[A.dofs];
    Real environment[A.dofs];
    Integer slots = max(3 * size(firstVertex,1),8 * size(solidRobot.owners,1));
    Real point[slots,3];
    Real normal[slots,3];
    Real gap[slots];
    Integer body[slots];
    Boolean complete;
    Real bodyPosition[A.bodies,3];
    Real bodyRotation[A.bodies,3,3];
    Real jointAxis[A.hinges,3];
    Real damping[A.dofs];
    Boolean solved;
  algorithm
    position := q;
    velocity := v;
    acceleration := warm;
    contactCount := 0;
    soleForce := zeros(2);
    converged := true;
    assert(substeps >= 1 and substeps <= 4, "Expected one to four MicroDuck substeps");
    for i in 1:4 loop
      if i > substeps then
        break;
      end if;
      (mass,bias,servo,bodyPosition,bodyRotation,jointAxis,damping) := A.motionSystem(
        rig, position, velocity, action, usePolicyPosition, policyPosition, gravity,
        smoothDryFriction = not useConstraintDryFriction, penaltyStops = not useConstraintJointLimits);
      (environment,,,,,,,,) := Loads.evaluate(rig.jawLength, bodyPosition, bodyRotation, jointAxis,
        velocity, gripActive, gripTarget, gripVelocity, waterHeight, waterVelocity, false, windENU);
      if useSolidPlankContacts then
        (point,normal,gap,body,contactCount,complete) := Solid.contacts(
          solidDeck,solidRobot,bodyPosition,bodyRotation,origin,slots);
      else
        (point, normal, gap, body, contactCount, complete) := Surface.contacts(
          vertices, edgeStart, neighbor, firstVertex, owner, meshMount, meshOrientation, meshRadius,
          bodyPosition, bodyRotation, Deck.facets, origin, Deck.gridMinimum, Deck.cellSize, Deck.cells,
          Deck.cellFirst, Deck.cellFacets, Deck.heightRange, Deck.maximumHorizontalNormal, margin, slots,
          Deck.cellPlanes);
      end if;
      assert(complete, "Boardwalk contact capacity exhausted");
      (position,velocity,acceleration,soleForce,solved) := ContactDynamics.advanceWith(
        point,normal,gap,body,contactCount,step,frictionCoefficient,bodyInverseWeight,jointDryFriction,
        jointInverseWeight,useConstraintJointLimits,position,velocity,acceleration,useWarmStart,
        bodyPosition,bodyRotation,jointAxis,mass,damping,servo + externalEffort + environment - bias,
        useSparseInertia,constraintSolver,velocitySolver);
      converged := converged and solved;
    end for;
  end tick;
initial equation
  if useSolidPlankContacts then
    assert(solidRobot.meshVertexFirst[1] == 1 and
      solidRobot.meshVertexFirst[solidRobot.meshCount+1] == solidRobot.vertexCount+1 and
      min(bodyInverseWeight) > 0 and margin == 0,
      "Supply the packed convex deck and robot with zero contact margin and positive inverse weights");
  else
    assert(min(meshRadius) > 0 and firstVertex[1] == 1 and edgeStart[vertexCount+1] == edgeCount+1
      and min(bodyIndex) >= 1 and max(bodyIndex) <= A.bodies and min(bodyInverseWeight) > 0,
      "Supply the packed Pollen hulls, native owner indices and positive contact inverse weights before initializing");
  end if;
equation
  when sample(period,period) then
    stepped = true;
    (q,v,a,contactCount,soleForce,solverConverged) = tick(step,physicsStepsPerTick,
      rig, vertices, edgeStart, neighbor, firstVertex, bodyIndex, meshMount, meshOrientation,
      meshRadius, boardwalkOrigin, useSolidPlankContacts, solidDeck, solidRobot,
      margin, frictionCoefficient, bodyInverseWeight,
      useConstraintDryFriction, useConstraintJointLimits, jointDryFriction, jointInverseWeight,
      if pre(stepped) then pre(q) else initialPosition, if pre(stepped) then pre(v) else initialVelocity,
      if pre(stepped) then pre(a) else initialAcceleration, useWarmStart,
      action, usePolicyPosition, policyPosition, gravity,
      gripActive, gripTarget, gripVelocity, waterHeight, waterVelocity, windENU, externalEffort, useSparseInertia,
      function solveConstraints(),function integrateVelocity());
  end when;
end MicroDuckBoardwalkPlant;
