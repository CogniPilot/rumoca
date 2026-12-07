// SPDX-License-Identifier: Apache-2.0
model MicroDuckConstraintSystemProbe
  "Advance the recorded MicroDuck arena using Modelica-assembled constraint rows"
  import Contact = Rumoca.Collision.PyramidalContact;
  constant Integer dofs = 26;
  constant Integer bodies = 17;
  constant Integer joints = 16;
  constant Integer contactSlots = 7;
  constant Integer rowCapacity = 48;
  constant Integer parent[bodies] = MicroDuckContactRowsProbe.parent;
  constant Integer firstDof[bodies] = MicroDuckContactRowsProbe.firstDof;
  constant Integer dofCount[bodies] = MicroDuckContactRowsProbe.dofCount;
  constant Integer joint[bodies] = {i - 1 for i in 1:bodies};

  input Real mass[dofs, dofs] = identity(dofs);
  input Real free[dofs] = zeros(dofs);
  input Real position[28] = cat(1, {0,0,0,1}, zeros(20), {1,0,0,0});
  input Real velocity[dofs] = zeros(dofs);
  input Real damping[dofs] = zeros(dofs);
  input Real bodyPosition[bodies, 3] = zeros(bodies, 3);
  input Real bodyRotation[bodies, 3, 3] = {identity(3) for i in 1:bodies};
  input Real bodyInverseWeight[bodies] = ones(bodies);
  input Real jointAnchor[joints, 3] = zeros(joints, 3);
  input Real jointAxis[joints, 3] = {{0,0,1} for i in 1:joints};
  input Real dryFriction[dofs] = zeros(dofs);
  input Real jointInverseWeight[dofs] = ones(dofs);
  input Real jointReference[dofs, 2] = {{0.02,1} for i in 1:dofs};
  input Real jointImpedance[dofs, 5] = {{0.9,0.95,0.001,0.5,2} for i in 1:dofs};
  input Integer contactCount = 0;
  input Integer bodyPair[contactSlots, 2] = fill(1, contactSlots, 2);
  input Integer contactDimension[contactSlots] = fill(3, contactSlots);
  input Real point[contactSlots, 3] = zeros(contactSlots, 3);
  input Real basis[contactSlots, 3, 3] = {identity(3) for i in 1:contactSlots};
  input Real friction[contactSlots, 5] = {{1,1,0,0,0} for i in 1:contactSlots};
  input Real gap[contactSlots] = zeros(contactSlots);
  input Real contactReference[contactSlots, 2] = {{0.02,1} for i in 1:contactSlots};
  input Real contactImpedance[contactSlots, 5] = {{0.9,0.95,0.001,0.5,2} for i in 1:contactSlots};
  input Real frictionImpedanceRatio = 1;
  output Real jacobian[rowCapacity, dofs];
  output Real reference[rowCapacity];
  output Real regularization[rowCapacity];
  output Real frictionLimit[rowCapacity];
  output Real rowCount;
  output Real acceleration[dofs];
  output Real force[rowCapacity];
  output Boolean converged;
  output Real positionNext[28];
  output Real velocityNext[dofs];
protected
  ArticulatedStepProbe solver(mass=mass, jacobian=jacobian, regularization=regularization,
    reference=reference, free=free, frictionLimit=frictionLimit,
    position=position, velocity=velocity, damping=damping);
equation
  (jacobian, reference, regularization, frictionLimit, rowCount) = Contact.assemble(
    rowCapacity, parent, firstDof, dofCount, joint, bodyPosition, bodyRotation, bodyInverseWeight,
    jointAnchor, jointAxis, velocity, dryFriction, jointInverseWeight, jointReference, jointImpedance,
    contactCount, bodyPair, contactDimension, point, basis, friction, gap,
    contactReference, contactImpedance, frictionImpedanceRatio, 0.005);
  acceleration = solver.acceleration;
  force = solver.force;
  converged = solver.converged;
  positionNext = solver.positionNext;
  velocityNext = solver.velocityNext;
end MicroDuckConstraintSystemProbe;
