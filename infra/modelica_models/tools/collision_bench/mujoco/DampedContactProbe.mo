// SPDX-License-Identifier: Apache-2.0
model DampedContactProbe
  parameter Real bodyMass = 1.7;
  parameter Real armature = 0.3;
  parameter Real damping = 8;
  parameter Real gravity = 9.81;
  parameter Real h = 0.005;
  parameter Real impedance = 0.95;
  parameter Real timeConstant = 0.02;
  input Real position = 0.02;
  input Real velocity = 0.3;
  output Real normalForce;
  output Real positionNext;
  output Real velocityNext;
protected
  Real mass;
  Real freeForce;
  Real referenceAcceleration[1];
  Real contactImpedance;
  Real regularization;
  Real q[1];
  Real v[1];
equation
  mass = bodyMass + armature;
  freeForce = -bodyMass * gravity - damping * velocity;
  (referenceAcceleration, contactImpedance) = Rumoca.Collision.PyramidalContact.referenceAcceleration(
    position, {velocity}, {timeConstant, 1}, {impedance, impedance, 0, 0.5, 2}, h);
  regularization = Rumoca.Collision.PyramidalContact.regularization(
    1 / bodyMass, 0, 1, impedance=contactImpedance);
  normalForce = if noEvent(position < 0) then Rumoca.Collision.normalConstraintForce(
    freeForce / mass, referenceAcceleration[1], 1 / mass, regularization) else 0;
  (q, v) = Rumoca.MultiBodyLie.Integration.dampedEuler([mass], {position}, {velocity},
    {freeForce + normalForce}, {damping}, h);
  positionNext = q[1];
  velocityNext = v[1];
end DampedContactProbe;
