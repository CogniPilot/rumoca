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
  Real referenceAcceleration;
  Real regularization;
  Real q[1];
  Real v[1];
equation
  mass = bodyMass + armature;
  freeForce = -bodyMass * gravity - damping * velocity;
  referenceAcceleration = -2 * velocity / (impedance * timeConstant)
    - impedance * position / (impedance * timeConstant)^2;
  regularization = (1 - impedance) / (impedance * bodyMass);
  normalForce = if noEvent(position < 0) then Rumoca.Collision.normalConstraintForce(
    freeForce / mass, referenceAcceleration, 1 / mass, regularization) else 0;
  (q, v) = Rumoca.MultiBodyLie.Integration.dampedEuler([mass], {position}, {velocity},
    {freeForce + normalForce}, {damping}, h);
  positionNext = q[1];
  velocityNext = v[1];
end DampedContactProbe;
