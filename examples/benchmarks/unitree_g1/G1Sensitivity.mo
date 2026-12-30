// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

model G1Sensitivity "Implicit pullback of the G1 constrained tree at the accepted active set"
  import D = HingeRig;
  import S = Rumoca.MultiBodyLie.HingeSensitivity;
  import O = Rumoca.MultiBodyLie.HingeObservations;
  import ContactAD = Rumoca.MultiBodyLie.CapsuleLoads;
  import L = Rumoca.MultiBodyLie.HingeLoads;
  extends G1Tree;

  function slidingProjection = Rumoca.MultiBodyLie.CapsuleLoads.movingNormal(
    redeclare function inverseRoot = DeviceRounding.inverseRoot);
  function shaftLoad = Rumoca.MultiBodyLie.CapsuleLoads.segmentPair(
    redeclare function projection = slidingProjection);
  function contactPairLoad = Rumoca.MultiBodyLie.CapsuleLoads.pairLoad(
    redeclare function segments = shaftLoad);

  function rootDirection
    input Real pose[7], rate[6], directions[24];
    output Real state[34];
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

  function constraintLoad
    input Real motion[9], gap, inverseWeight, mu, residual[4];
    input Boolean four, limit;
    output Real value[11];
  algorithm
    value := S.contactLoad(motion,gap,inverseWeight,mu,residual,four,limit,D.solref,D.solimp,D.stepSize);
  end constraintLoad;

  function dualDynamics "Apply M y from Q y without multiplying by the ill-conditioned inertia"
    import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
    input Integer i;
    input Real values[5] "Seed of advanced acceleration, y, joint angle, rate and target";
    output Real result[2];
  protected
    Real command, requested;
  algorithm
    command := min(Scene.controlRange[i,2],max(Scene.controlRange[i,1],values[5]));
    requested := Rumoca.MultiBodyLie.HingeSteps.pdDemand(Scene.kp[i],Scene.kd[i],
      values[3],values[4],command,true);
    result[1] := fma(-D.stepSize*(Scene.kd[i]+D.damping[i]),values[2],values[1]);
    result[2] := if abs(requested)>=D.effortLimit[i] then -Scene.kd[i] else 0.0;
    annotation(Documentation(info="<html><p>From Q = M + h C, M y = bar(z) - h C y.
The second output supplies the extra velocity derivative for the training
variant that keeps actuator damping when torque saturates. The exact
derivative of clipped torque ignores this term.</p></html>"));
  end dualDynamics;

  output Real observedRoot[13], observedChild[13], firstMoment[4], subtreeCenter[3], centerVelocity[6];
  output Real twistLoad[9], bodyLoad[6], hingeLoad[14], rootLoad[13];
  output Real turnGradient[7], rootWork[13], bodyWork[34];
  input Integer slot = 0;
  output Real dualTerms[2], quotient[1], drive[6];
  output Real pairLoad[12], floorLoad[6], floorWitness[13], xy[2], pairWitness[13];
  input Real bodyState[34] = ones(34);
  output Real pointVelocity[18], localFrame[9], worldLoad[21], columnLoad[7], rotationTorque[3], jointWork[42], geometryLoad[6];
  output Real rotationNext[4], rootState[34], descendant[34], contribution[1], projections[9], constraintValue[1], response[11];
equation
  when tick then
    bodyWork = L.bodyWork(sample(bodyState),sample(sampleValues[1:11]));
    rootWork = L.rootWork(sample(bodyState),sample(q[1:4]),sample(v[1:34]));
    twistLoad = O.twistLoad(sample(bodyState[1:13]),sample(q[1:3]),sample(v[1:6]));
    bodyLoad = O.bodyLoad(sample(q[1:4]),sample(q[5:8]),sample(q[9:11]),
      sample(q[12:14]),sample(q[15:17]),sample(q[18:21]));
    hingeLoad = O.hingeLoad(sample(bodyState[1:12]),sample(q[1:3]),sample(q[4:6]),
      sample(v[1]),sample(v[2:4]));
    rootLoad = O.rootLoad(sample(bodyState[1:12]),sample(q[1:4]),sample(q[5:8]),
      sample(v[1:3]),sample(q[9:12]),sample(q[13:16]));
    observedRoot = O.root(sample(q[1:7]),sample(v[1:6]));
    observedChild = O.child(sample(bodyState[1:13]),sample(sampleValues[1:14]),sample(v[1]));
    firstMoment = O.moment(sample(q[1:7]),sample(sampleValues[1:4]));
    subtreeCenter = O.center(sample(sampleValues[1:4]));
    centerVelocity = O.twist(sample(bodyState[1:13]),sample(q[1:3]));
    quotient = Rumoca.LinearAlgebra.ColumnCholesky.quotient(sample(operands[1]),sample(operands[2]));
    // Keep passive and active adjoints separate until each has accumulated its force.
    drive = jointLaw(sample(index),sample(v[1:4]),sample(plane));
    dualTerms = dualDynamics(sample(index),sample(v[1:5]));
    floorLoad = ContactAD.floorLoad(sample(q[1:8]),sample(v[1:13]),sample(slot),sample(v[14:26]));
    floorWitness = Rumoca.MultiBodyLie.CapsuleManifold.floorWitness(
      sample(q[1:3]),sample(q[4:6]),sample(v[1]),sample(v[2]),sample(slot));
    xy = S.fractions(sample(q[1:8]),sample(q[9:16]),sample(slot));
    pairLoad = contactPairLoad(sample(q[1:8]),sample(q[9:16]),sample(v[1:2]),
      sample(v[3:15]),sample(v[16:28]),sample(plane),sample(plane));
    pairWitness = S.pairWitness(sample(q[1:8]),sample(q[9:16]),sample(v[1:2]),sample(v[3:5]),sample(plane));
    constraintValue = constraintWork(sample(v[1:9]),sample(q[1]),sample(q[2]),sample(q[3]),sample(v[10:13]),sample(plane),sample(plane));
    response = constraintLoad(sample(v[1:9]),sample(q[1]),sample(q[2]),sample(q[3]),sample(v[10:13]),sample(plane),sample(plane));
    rotationNext = S.turn(sample(q[4:7]),sample(v[4:6]),sample(sampleValues[1]));
    turnGradient = S.turnPullback(sample(q[4:7]),sample(v[4:6]),sample(sampleValues[1]),sample(bodyState[1:4]));
    rootState = rootDirection(sample(q[1:7]),sample(v[1:6]),sample(bodyState[1:24]));
    descendant = S.descend(sample(bodyState),sample(sampleValues[1:14]),sample(v[1:5]));
    contribution = S.work(sample(bodyState),sample(sampleValues[1:11]));
    worldLoad = S.worldLoad(sample(v[1:9]),sample(v[10:20]),sample(q[1:18]));
    columnLoad = S.columnLoad(sample(q[1:3]),sample(q[4:6]),sample(q[7:9]),
      sample(q[10:12]),sample(v[1:9]),sample(v[10]));
    rotationTorque = L.rotationTorque(sample(q[1:4]),sample(q[5:8]));
    geometryLoad = L.geometryLoad(sample(q[1:3]),sample(q[4:6]),sample(v[1:6]));
    jointWork = L.jointWork(sample(bodyState),sample(q[1:3]),sample(q[4:6]),sample(q[7:11]),sample(v[1:34]),sample(plane));
    pointVelocity = S.contactContribution(sample(v[1:18]),sample(q[1:3]),sample(q[4:6]),
      sample(q[7:9]),sample(q[10:12]),sample(operands[1]));
    localFrame = S.localFrame(sample(v[1:9]),sample(q[1:9]));
    projections = S.projections(sample(sampleValues),sample(q[1:3]),sample(v[1:13]));
  end when;
end G1Sensitivity;
