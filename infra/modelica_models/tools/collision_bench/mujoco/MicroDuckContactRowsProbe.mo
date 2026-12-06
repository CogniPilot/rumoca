// SPDX-License-Identifier: Apache-2.0
model MicroDuckContactRowsProbe
  "Assemble contact rows from geometry and hinge kinematics"
  import Contact = Rumoca.Collision.PyramidalContact;
  constant Integer dofs = 26;
  constant Integer bodies = 17;
  constant Integer hingesAndFreeJoints = 16;
  constant Integer parent[bodies] = {0,1,2,3,4,5,6,2,8,9,10,2,12,13,14,15,1};
  constant Integer firstDof[bodies] = {0,1,7,8,9,10,11,12,13,14,15,16,17,18,19,20,21};
  constant Integer dofCount[bodies] = {0,6,1,1,1,1,1,1,1,1,1,1,1,1,1,1,6};
  constant Integer joint[bodies] = {i - 1 for i in 1:bodies};

  input Real bodyPosition[bodies, 3] = zeros(bodies, 3);
  input Real bodyRotation[bodies, 3, 3] = {identity(3) for i in 1:bodies};
  input Real jointAnchor[hingesAndFreeJoints, 3] = zeros(hingesAndFreeJoints, 3);
  input Real jointAxis[hingesAndFreeJoints, 3] = {{0,0,1} for i in 1:hingesAndFreeJoints};
  input Real velocity[dofs] = zeros(dofs);
  input Integer bodyA = 1;
  input Integer bodyB = 2;
  input Real point[3] = zeros(3);
  input Real basis[3, 3] = identity(3);
  input Real friction[5] = {1,1,0,0,0};
  input Integer dimension = 3;
  input Real distance = 0;
  input Real margin = 0;
  input Real solverReference[2] = {0.02,1};
  input Real solverImpedance[5] = {0.9,0.95,0.001,0.5,2};
  input Real inverseWeight[bodies] = ones(bodies);
  input Real frictionImpedanceRatio = 1;
  output Real jacobian[10, dofs];
  output Integer rowCount;
  output Real rowVelocity[10];
  output Real referenceAcceleration[10];
  output Real impedance;
  output Real regularization;
  output Real diagonalApproximation;
protected
  Real linearA[3, dofs];
  Real linearB[3, dofs];
  Real angularA[3, dofs];
  Real angularB[3, dofs];
equation
  (linearA, angularA) = Contact.pointJacobians(bodyA, dofs, parent, firstDof, dofCount, joint,
    bodyPosition, bodyRotation, jointAnchor, jointAxis, point);
  (linearB, angularB) = Contact.pointJacobians(bodyB, dofs, parent, firstDof, dofCount, joint,
    bodyPosition, bodyRotation, jointAnchor, jointAxis, point);
  (jacobian, rowCount) = Contact.rows(linearB - linearA, angularB - angularA, basis, friction, dimension);
  rowVelocity = jacobian * velocity;
  (referenceAcceleration, impedance) = Contact.referenceAcceleration(
    distance - margin, rowVelocity, solverReference, solverImpedance, 0.005);
  (regularization, diagonalApproximation) = Contact.regularization(
    inverseWeight[bodyA] + inverseWeight[bodyB], friction[1], dimension, frictionImpedanceRatio, impedance);
end MicroDuckContactRowsProbe;
