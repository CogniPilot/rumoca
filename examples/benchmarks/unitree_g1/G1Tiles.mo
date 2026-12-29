// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model G1Tiles "G1 split deployment and independent point functions used by the tiled solve"
  import Rig = HingeRig;
  import Products = Rumoca.LinearAlgebra.FusedProducts;
  import Cholesky = Rumoca.LinearAlgebra.ColumnCholesky;
  import Stages = Rumoca.MultiBodyLie.PyramidSteps;
  extends G1Split;
  partial package TreeData "Scene-specific physical parameters of the plant"
    constant Boolean affineDrive;
    constant Real meanInertia;
    constant Integer iterations;
    constant Real freeBodies[:,11] "Additional free bodies in the mass, center, principal, quaternion layout";
    constant Real bodyInvWeight[30];
    constant Real hingeInvWeight[29];
    constant Real controlRange[29,2];
    constant Real armature[29];
    constant Real kp[29];
    constant Real kd[29];
    constant Real geomOrientation[33,4];
    constant Real geomHalfLength[33];
  end TreeData;
  package TrainingData
    extends TreeData(affineDrive=false,meanInertia=Rig.meanInertia,iterations=10,
      freeBodies=zeros(0,11),bodyInvWeight=Rig.bodyInvWeight,hingeInvWeight=Rig.hingeInvWeight,
      controlRange=Rig.controlRange,armature=Rig.armature,kp=Rig.kp,kd=Rig.kd,
      geomOrientation=Rig.geomOrientation,geomHalfLength=Rig.geomHalfLength);
  end TrainingData;
  replaceable package Scene = TrainingData constrainedby TreeData;
  function diagonal = Cholesky.pivot(redeclare function estimate = DeviceRounding.inverseRoot);

  function implicitParameters
    import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
    input Integer i;
    input Real diagonalIn;
    output Real result[7];
  algorithm
    result[1] := if i <= size(Scene.kd,1) then
      fma(Rig.stepSize,Rig.damping[i]+Scene.kd[i],diagonalIn) else diagonalIn;
    result[2:7] := {Rig.stepSize,1/((35+6*size(Scene.freeBodies,1))*Scene.meanInertia),
      1e-8,1.0*Scene.iterations,40,1e30};
  end implicitParameters;

  function updateBase
    input Real position[7], velocity[6];
    output Real result[7];
  algorithm
    result := DeviceRounding.integrate(position,velocity,Rig.stepSize);
  end updateBase;

  input Real operands[10] = ones(10);
  output Real combineOut[2];
  output Real scaleOut[1];
  output Real accumulateOut[2];
  output Real reciprocalOut[1];
  output Real pivotOut[2];
  output Real projectOut[4];
  output Real pullbackOut[3];
  output Real transposeTermOut[1];
  output Real curvatureOut[5];
  output Real applyCurvatureOut[3];
  output Real rankUpdateOut[1];
  output Real lossOut[1];
  output Real penaltyOut[3];
  output Real rayOut[3];
  output Real bracketOut[6];
  output Real convergedOut[2];
  input Integer hingeIndex(min=1,max=29) = 1;
  output Real configuration[7], base[7];
equation
  when tick then
    combineOut = Products.combine(sample(operands[1:2]));
    scaleOut = Products.scale(sample(operands[1:2]));
    accumulateOut = Products.accumulate(sample(operands[1:3]));
    reciprocalOut = Cholesky.reciprocal(sample(operands[1:1]));
    pivotOut = diagonal(sample(operands[1:1]));
    projectOut = Stages.project(sample(operands[1:4]));
    pullbackOut = Stages.pullback(sample(operands[1:5]));
    transposeTermOut = Products.transposeTerm(sample(operands[1:6]));
    curvatureOut = Stages.curvature(sample(operands[1:5]));
    applyCurvatureOut = Stages.applyCurvature(sample(operands[1:8]));
    rankUpdateOut = Products.rankUpdate(sample(operands[1:7]));
    lossOut = Stages.loss(sample(operands[1:5]));
    penaltyOut = Stages.penalty(sample(operands[1:3]));
    rayOut = Stages.ray(sample(operands[1:6]));
    bracketOut = Stages.bracket(sample(operands[1:10]));
    convergedOut = Stages.converged(sample(operands[1:5]));
    configuration = implicitParameters(sample(hingeIndex),sample(u[1]));
    base = updateBase(sample(q[1:7]),sample(v[1:6]));
  end when;
end G1Tiles;
