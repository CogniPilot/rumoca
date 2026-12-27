// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

model G1Sensitivity "Implicit pullback of the G1 constrained tree at the accepted active set"
  import D = RumPakStd.Entities.UnitreeG1.Data;
  import S = Rumoca.MultiBodyLie.HingeSensitivity;
  extends G1Tree;

  function rootDirection
    input Real pose[7], rate[6], directions[24];
    output Real state[46];
  algorithm
    state := S.root(pose,rate,D.gravity,
      {directions[1:6],directions[7:12],directions[13:18],directions[19:24]});
  end rootDirection;

  function constraintWork
    input Real motion[9], gap, inverseWeight, mu, residual[4];
    input Boolean four, limit;
    output Real value[1];
  algorithm
    value := S.contactWork(motion,gap,inverseWeight,mu,residual,four,limit,D.solref,D.solimp,D.stepSize);
  end constraintWork;

  function dualDynamics "Apply M y from Q y without multiplying by the ill-conditioned inertia"
    import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
    input Integer i;
    input Real values[5] "Seed of advanced acceleration, y, joint angle, rate and target";
    output Real result[2];
  protected
    Real command, requested;
  algorithm
    command := min(D.controlRange[i,2],max(D.controlRange[i,1],values[5]));
    requested := Rumoca.MultiBodyLie.HingeSteps.pdDemand(D.kp[i],D.kd[i],
      values[3],values[4],command,true);
    result[1] := fma(-D.stepSize*(D.kd[i]+D.damping[i]),values[2],values[1]);
    result[2] := if abs(requested)>=D.effortLimit[i] then -D.kd[i] else 0.0;
    annotation(Documentation(info="<html><p>From Q = M + h C, M y = bar(z) - h C y.
The second output supplies the extra velocity derivative for the training
variant that keeps actuator damping when torque saturates. The exact
derivative of clipped torque ignores this term.</p></html>"));
  end dualDynamics;

  input Integer slot = 0;
  output Real dualTerms[2], quotient[1], drive[6];
  output Real floorWitness[13], xy[2], pairWitness[13];
  input Real bodyState[46] = ones(46);
  output Real pointVelocity[9], localFrame[9];
  output Real rotationNext[4], rootState[46], descendant[46], contribution[1], projections[9], constraintValue[1];
equation
  when tick then
    quotient = S.quotient(sample(operands[1]),sample(operands[2]));
    drive = jointLaw(sample(index),sample(v[1:3]),sample(plane));
    dualTerms = dualDynamics(sample(index),sample(v[1:5]));
    floorWitness = Rumoca.MultiBodyLie.CapsuleManifold.floorWitness(
      sample(q[1:3]),sample(q[4:6]),sample(v[1]),sample(v[2]),sample(slot));
    xy = S.fractions(sample(q[1:8]),sample(q[9:16]),sample(slot));
    pairWitness = S.pairWitness(sample(q[1:8]),sample(q[9:16]),sample(v[1:2]),sample(v[3:5]),sample(plane));
    constraintValue = constraintWork(sample(v[1:9]),sample(q[1]),sample(q[2]),sample(q[3]),sample(v[10:13]),sample(plane),sample(plane));
    rotationNext = S.turn(sample(q[4:7]),sample(v[4:6]),sample(sampleValues[1]));
    rootState = rootDirection(sample(q[1:7]),sample(v[1:6]),sample(bodyState[1:24]));
    descendant = S.descend(sample(bodyState),sample(q[1:3]),sample(sampleValues[1:14]),sample(v[1:5]));
    contribution = S.work(sample(bodyState),sample(q[1:3]),sample(sampleValues[1:11]));
    pointVelocity = S.contactContribution(sample(v[1:9]),sample(q[1:3]),sample(q[4:6]),
      sample(q[7:9]),sample(q[10:12]),sample(operands[1]));
    localFrame = S.localFrame(sample(v[1:9]),sample(q[1:9]));
    projections = S.projections(sample(sampleValues),sample(q[1:3]),sample(v[1:13]));
  end when;
end G1Sensitivity;
