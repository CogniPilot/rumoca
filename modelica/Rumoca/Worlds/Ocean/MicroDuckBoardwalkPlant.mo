// SPDX-License-Identifier: Apache-2.0
within Rumoca.Worlds.Ocean;
model MicroDuckBoardwalkPlant "Fifteen-hinge MicroDuck with finite boardwalk collision and clocked contact dynamics"
  import A = Rumoca.Systems.Humanoid.Microduck.ArticulatedMechanics;
  import Deck = Rumoca.Worlds.Ocean.Boardwalk;
  import Contact = Rumoca.Collision.PyramidalContact;
  import Solver = Rumoca.Collision.UnilateralSolver;
  import MeshPlane = Rumoca.Collision.MeshPlane;
  import Surface = Rumoca.Collision.TriangulatedDeck;
  import Solid = Rumoca.Collision.SolidConvexDeck;
  import Tree = Rumoca.MultiBodyLie.Math;
  import Inertia = Rumoca.MultiBodyLie.TreeInertia;
  import Loads = Rumoca.Worlds.Ocean.MicroDuckLoads;

  parameter A.Geometry rig = A.geometry() "Native MicroDuck calibration";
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
  final parameter A.ReferenceInertia referenceInertia = A.referenceInertia(rig);
  parameter Real bodyInverseWeight[A.bodies] = referenceInertia.body[:,1]
    "Mean linear inverse inertia at each body centre of mass in the reference pose";
  parameter Real boardwalkOrigin[3] = Deck.origin "Deck frame origin in plant ENU";
  parameter Real frictionCoefficient(min=0) = 1;
  parameter Boolean useConstraintDryFriction = false
    "Use Pollen's bounded joint-friction rows in place of the continuous servo approximation";
  parameter Boolean useConstraintJointLimits = useConstraintDryFriction
    "Assemble the Pollen hinge stops in the coupled contact solve";
  parameter Real jointInverseWeight[A.dofs](each min=0) = referenceInertia.coordinate
    "Inverse inertia used for scalar joint constraints in the reference pose";
  parameter Real margin(min=0,unit="m") = 0;
  parameter Integer physicsStepsPerTick(min=1,max=4) = 4;
  parameter Real initialPosition[A.positions] =
    cat(1, Deck.origin + {0.12,0,0.11812345278128612}, {1,0,0,0}, A.home);
  parameter Real initialVelocity[A.dofs] = zeros(A.dofs);
  parameter Real initialAcceleration[A.dofs] = zeros(A.dofs);
  parameter Boolean useWarmStart = true;
  parameter Boolean useSparseInertia = false "Choose leaf-first sparse factorization for rigid inertia";

  input Real action[A.hinges] = A.closedAction "Normalized servos, including the jaw at index 10";
  input Boolean usePolicyPosition = true;
  input Real policyPosition[A.hinges] = A.home "Native walking-policy targets, with jaw slot skipped";
  input Real gravity[3] = {0,0,-9.80665};
  input Real gripActive = 0 "Rope load is enabled above 0.5";
  input Real gripTarget[3] = zeros(3) "Rope grip point in plant ENU";
  input Real gripVelocity[3] = zeros(3) "Grip-point velocity in plant ENU";
  input Real waterHeight = -1000 "Local water surface elevation in plant ENU";
  input Real waterVelocity[3] = zeros(3) "Local current in plant ENU";
  input Real externalEffort[A.dofs] = zeros(A.dofs) "World force, local trunk torque, and native joint torques";
  output Real position[A.positions];
  output Real velocity[A.dofs];
  output Real acceleration[A.dofs];
  discrete output Integer contactCount(start=0,fixed=true) "Active contact points at the last substep";
  discrete output Real soleForce[2](each start=0,each fixed=true) "Actual vertical ENU contact load of each sole";
  discrete output Boolean solverConverged(start=true,fixed=true);

protected
  constant Real step(unit="s") = 0.005;
  final parameter Real period(unit="s") = physicsStepsPerTick * step;
  final parameter Real jointDryFriction[A.dofs] = if useConstraintDryFriction then
    cat(1, zeros(6), fill(A.pollenDryFriction, A.jawJoint - 1), {0.0},
      fill(A.pollenDryFriction, A.hinges - A.jawJoint)) else zeros(A.dofs);
  discrete Boolean stepped(start=false,fixed=true);
  discrete Real q[A.positions](each start=0,each fixed=true);
  discrete Real v[A.dofs](each start=0,each fixed=true);
  discrete Real a[A.dofs](each start=0,each fixed=true);

  function solveBoardwalk "Assemble and solve physical contact rows against the static deck"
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
    input Real jointDryFriction[A.dofs];
    input Real jointInverseWeight[A.dofs];
    input Boolean useJointLimits;
    input Real hingePosition[A.hinges];
    input Real bodyPosition[A.bodies,3];
    input Real bodyRotation[A.bodies,3,3];
    input Real jointAxis[A.hinges,3];
    input Real velocity[A.dofs];
    input Real mass[A.dofs,A.dofs];
    input Real freeAcceleration[A.dofs];
    input Real warmAcceleration[A.dofs];
    output Real acceleration[A.dofs];
    output Integer contactCount;
    output Real soleForce[2];
    output Boolean converged;
  protected
    Integer slots = max(3 * size(firstVertex,1),8 * size(solidRobot.owners,1));
    Integer rows = 4 * slots + A.dofs + A.hinges;
    // Slot one is the fixed world body. The native tree remains rooted at its trunk.
    constant Integer parent[A.bodies+1] = {0,1,2,3,4,5,6,2,8,9,10,11,2,13,14,15,16};
    constant Integer firstDof[A.bodies+1] = {0,1,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21};
    constant Integer dofCount[A.bodies+1] = {0,6,1,1,1,1,1,1,1,1,1,1,1,1,1,1,1};
    constant Integer joint[A.bodies+1] = {0,0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15};
    Real point[slots,3];
    Real normal[slots,3];
    Real gap[slots];
    Integer body[slots];
    Boolean complete;
    Real basis[slots,3,3];
    Integer pair[slots,2];
    Real jacobian[rows,A.dofs];
    Real reference[rows];
    Real diagonal[rows];
    Real frictionLimit[rows];
    Real forces[rows];
    Real first24[24];
    Real first48[48];
    Real rowCount;
    Integer rowsPerPoint;
    Integer first;
    Integer foot;
    Real vertical;
  algorithm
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
    soleForce := zeros(2);
    if contactCount == 0 and max(jointDryFriction) == 0 and not useJointLimits then
      acceleration := freeAcceleration;
      converged := true;
      return;
    end if;
    basis := zeros(slots,3,3);
    pair := fill(1,slots,2);
    rowsPerPoint := if frictionCoefficient > 0 then 4 else 1;
    for i in 1:slots loop
      if i > contactCount then
        break;
      end if;
      pair[i,2] := body[i] + 1;
      basis[i,:,:] := MeshPlane.contactFrame(normal[i,:]);
    end for;
    (jacobian, reference, diagonal, frictionLimit, rowCount) := Contact.assemble(
      rows, parent, firstDof, dofCount, joint,
      cat(1,zeros(1,3),bodyPosition), cat(1,{identity(3)},bodyRotation),
      cat(1,{0.0},bodyInverseWeight), bodyPosition[2:A.bodies,:], jointAxis,
      velocity, jointDryFriction, jointInverseWeight, {{0.02,1} for i in 1:A.dofs},
      {{0.9,0.95,0.001,0.5,2} for i in 1:A.dofs}, contactCount, pair,
      fill(if rowsPerPoint == 4 then 3 else 1, slots),
      point, basis, {{frictionCoefficient,frictionCoefficient,0,0,0} for i in 1:slots}, gap,
      {{0.02,1} for i in 1:slots}, {{0.9,0.95,0.001,0.5,2} for i in 1:slots}, 1, step,
      limitDof=7:A.dofs, limitPosition=hingePosition,
      limitRange={{A.minimum[i],A.maximum[i]} for i in 1:A.hinges}, enableJointLimits=useJointLimits);
    forces := zeros(rows);
    // Zero rows contribute neither inertia nor force. Solve the smallest fixed
    // block that contains all witnesses and retain full capacity for a fall.
    if rows >= 24 and rowCount <= 24 then
      (acceleration, first24, converged) := Solver.solve(
        mass, jacobian[1:24,:], diagonal[1:24], reference[1:24], freeAcceleration,
        1e-10, 24, frictionLimit[1:24], warmAcceleration, 1e-26, 1e-13);
      forces[1:24] := first24;
    elseif rows >= 48 and rowCount <= 48 then
      (acceleration, first48, converged) := Solver.solve(
        mass, jacobian[1:48,:], diagonal[1:48], reference[1:48], freeAcceleration,
        1e-10, 24, frictionLimit[1:48], warmAcceleration, 1e-26, 1e-13);
      forces[1:48] := first48;
    else
      (acceleration, forces, converged) := Solver.solve(
        mass, jacobian, diagonal, reference, freeAcceleration,
        1e-10, 24, frictionLimit, warmAcceleration, 1e-26, 1e-13);
    end if;
    first := integer(rowCount) - rowsPerPoint * contactCount + 1;
    for i in 1:slots loop
      if i > contactCount then
        break;
      end if;
      if body[i] == 6 or body[i] == 16 then
        vertical := 0;
        for offset in 0:3 loop
          if offset >= rowsPerPoint then
            break;
          end if;
          vertical := vertical + jacobian[first+offset,3] * forces[first+offset];
        end for;
        foot := if body[i] == 6 then 1 else 2;
        soleForce[foot] := soleForce[foot] + vertical;
      end if;
      first := first + rowsPerPoint;
    end for;
  end solveBoardwalk;

  function tick "Advance the articulated tree and finite contact solver together at each physics substep"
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
    input Real waterVelocity[3];
    input Real externalEffort[A.dofs];
    input Boolean useSparseInertia = false;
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
    Real packedMass[A.inertiaEntries];
    Real freeEffort[A.dofs];
    Real freeAcceleration[A.dofs];
    Boolean inertiaFactored;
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
      environment := zeros(A.dofs);
      if gripActive > 0.5 or waterHeight - position[3] + 0.09 > 0 then
        (environment,,,,,,,,) := Loads.evaluate(rig.jawLength, bodyPosition, bodyRotation, jointAxis,
          velocity, gripActive, gripTarget, gripVelocity, waterHeight, waterVelocity, false);
      end if;
      freeEffort := servo + externalEffort + environment - bias;
      if useSparseInertia then
        packedMass := Inertia.packLower(mass,A.inertiaRowStart,A.inertiaColumn);
        (freeAcceleration,inertiaFactored) := Inertia.solve(packedMass,freeEffort,A.inertiaRowStart,A.inertiaColumn);
      else
        packedMass := zeros(A.inertiaEntries);
        inertiaFactored := false;
      end if;
      if not inertiaFactored then
        freeAcceleration := Tree.solveSPD(mass,freeEffort);
      end if;
      (acceleration,contactCount,soleForce,solved) := solveBoardwalk(
        vertices, edgeStart, neighbor, firstVertex, owner, meshMount, meshOrientation, meshRadius,
        origin, useSolidPlankContacts, solidDeck, solidRobot, margin, frictionCoefficient,
        bodyInverseWeight, jointDryFriction, jointInverseWeight,
        useConstraintJointLimits, position[8:A.positions], bodyPosition, bodyRotation, jointAxis,
        velocity, mass, freeAcceleration, if useWarmStart then acceleration else freeAcceleration);
      converged := converged and solved;
      (position,velocity) := A.integrate(mass,position,velocity,acceleration,damping,step,inertiaFactored,packedMass);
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
  position = if stepped then q else initialPosition;
  velocity = if stepped then v else initialVelocity;
  acceleration = if stepped then a else initialAcceleration;
  when sample(period,period) then
    stepped = true;
    (q,v,a,contactCount,soleForce,solverConverged) = tick(physicsStepsPerTick,
      rig, vertices, edgeStart, neighbor, firstVertex, bodyIndex, meshMount, meshOrientation,
      meshRadius, boardwalkOrigin, useSolidPlankContacts, solidDeck, solidRobot,
      margin, frictionCoefficient, bodyInverseWeight,
      useConstraintDryFriction, useConstraintJointLimits, jointDryFriction, jointInverseWeight,
      if pre(stepped) then pre(q) else initialPosition, if pre(stepped) then pre(v) else initialVelocity,
      if pre(stepped) then pre(a) else initialAcceleration, useWarmStart,
      action, usePolicyPosition, policyPosition, gravity,
      gripActive, gripTarget, gripVelocity, waterHeight, waterVelocity, externalEffort, useSparseInertia);
  end when;
end MicroDuckBoardwalkPlant;
