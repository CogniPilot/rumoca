// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model G1Tree "Hinge-tree operators with constants bound to the G1 plant"
  import D = HingeRig;
  import C = RumPakStd.Entities.UnitreeG1.Contacts;
  import K = Rumoca.MultiBodyLie.FusedKinematics;
  import H = Rumoca.MultiBodyLie.HingeSteps;
  import R = Rumoca.MultiBodyLie.RootFrame;
  import dot3 = Rumoca.LinearAlgebra.FusedProducts.dot3;
  import P = Rumoca.MultiBodyLie.PyramidBlocks;
  import M = Rumoca.MultiBodyLie.CapsuleManifold;
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
  extends G1Tiles;
  final parameter Integer treeParent[size(D.parent,1)] = D.parent;

  function initialize
    input Real root[7], velocity[6];
    output Real start[16];
  protected
    Real normalized[4];
  algorithm
    normalized := root[4:7]*DeviceRounding.inverseNorm(root[4:7]);
    start := cat(1,root[1:3],normalized,K.rotate(normalized,velocity[4:6]),zeros(3),-D.gravity);
  end initialize;

  function hingeData
    input Integer i;
    input Real angle;
    output Real joint[15];
  protected
    Real a;
  algorithm
    a := 0.5*angle;
    joint := cat(1,D.offset[i,:],D.mountOrientation[i,:],{cos(a)},sin(a)*D.axis[i,:],
      D.axis[i,:],{1.0*D.parent[i+1]});
  end hingeData;

  function bodyData
    input Integer i;
    input Real offset[3];
    output Real data[11];
  protected
    Real center[3];
  algorithm
    if size(Scene.freeBodies,1) > 0 and i > size(D.bodyMass,1) then
      data := Scene.freeBodies[i-size(D.bodyMass,1),:];
    else
      center := D.center[i,:];
      if i == 16 then
        center := center+offset;
      end if;
      data := cat(1,{D.bodyMass[i]},center,D.principal[i,:],D.inertiaOrientation[i,:]);
    end if;
  end bodyData;

  function jointLaw "Actuator, hinge limit and inertia parameters of one joint"
    input Integer i;
    input Real qv[4] "Angle, motor rate, commanded angle and passive rate";
    input Boolean affine;
    output Real data[6];
  protected
    Real command, demanded, effort, limit[2];
  algorithm
    // At an unchanged endpoint the actuator passes the command derivative.
    // NablaEngine 1.0.5 forest_engine/step.py and adjoint.py (Apache-2.0).
    command := if qv[3] < Scene.controlRange[i,1] then Scene.controlRange[i,1]
      elseif qv[3] > Scene.controlRange[i,2] then Scene.controlRange[i,2]
      else qv[3];
    demanded := H.pdDemand(Scene.kp[i],Scene.kd[i],qv[1],qv[2],command,affine);
    effort := fma(-D.damping[i],qv[4],min(D.effortLimit[i],max(-D.effortLimit[i],demanded)));
    limit := H.limit(qv[1],D.jointRange[i,:]);
    data := {effort,Scene.armature[i],limit[1],limit[2],Scene.hingeInvWeight[i],Scene.bodyInvWeight[i+1]};
  end jointLaw;

  function jointData
    input Integer i;
    input Real qv[3];
    output Real data[6];
  algorithm
    data := jointLaw(i,{qv[1],qv[2],qv[3],qv[2]},Scene.affineDrive);
  end jointData;

  function baseAxes
    input Real orientation[4];
    output Real result[9];
  algorithm
    result := cat(1,K.rotate(orientation,{1,0,0}),K.rotate(orientation,{0,1,0}),
      K.rotate(orientation,{0,0,1}));
  end baseAxes;

  function baseRhs
    input Real orientation[4], wrench[6];
    output Real result[6];
  algorithm
    result := cat(1,-wrench[1:3],-R.inverseRotate(orientation,wrench[4:6]));
  end baseRhs;

  function effort
    input Real motor, axis[3], moment[3];
    output Real result[1];
  algorithm
    result[1] := motor-dot3(axis,moment);
  end effort;

  function geomData
    input Integer i;
    output Real shape[11];
  algorithm
    shape := cat(1,{1.0*D.body[i]},D.geomCenter[i,:],Scene.geomOrientation[i,:],
      {Scene.geomHalfLength[i],D.radius[i],Scene.bodyInvWeight[D.body[i]]});
  end geomData;

  function pairData
    input Integer i;
    output Real pair[2];
  algorithm
    pair := {1.0*D.pair[i,1],1.0*D.pair[i,2]};
  end pairData;

  function contactData
    input Integer i;
    input Real fric;
    output Real params[2];
  algorithm
    params := {1.0*D.contactDimension[i],C.slidingCoefficient(i,fric)};
  end contactData;

  function rowTerms
    input Real gap, inverseWeight;
    output Real terms[3];
  algorithm
    (terms[1],terms[2],terms[3]) := P.coefficients(D.solref,D.solimp,gap,D.stepSize,inverseWeight);
  end rowTerms;

  input Real sampleValues[18] = ones(18);
  input Integer index(min=1,max=29) = 1;
  input Boolean plane = false;
  input Boolean regularize = false;
  output Real initializeResult[16];
  output Real hingeDataResult[15];
  output Real bodyDataResult[11];
  output Real jointDataResult[6];
  output Real baseAxesResult[9];
  output Real baseRhsResult[6];
  output Real effortResult[1];
  output Real geomDataResult[11];
  output Real pairDataResult[2];
  output Real contactDataResult[2];
  output Real rowTermsResult[3];
  output Real placeResult[10];
  output Real descendResult[9];
  output Real spatialResult[16];
  output Real ascendResult[16];
  output Real hingeResult[6];
  output Real momentumResult[6];
  output Real massResult[1];
  output Real referenceResult[2];
  output Real jacobianResult[3];
  output Real geomPoseResult[9];
  output Real candidateResult[2];
  output Real manifoldResult[28];
  output Real inverseWeightResult[1];
equation
  when tick then
    initializeResult = initialize(sample(sampleValues[1:7]),sample(sampleValues[2:7]));
    hingeDataResult = hingeData(sample(index),sample(sampleValues[2]));
    bodyDataResult = bodyData(sample(index),sample(sampleValues[2:4]));
    jointDataResult = jointData(sample(index),sample(sampleValues[2:4]));
    baseAxesResult = baseAxes(sample(sampleValues[1:4]));
    baseRhsResult = baseRhs(sample(sampleValues[1:4]),sample(sampleValues[2:7]));
    effortResult = effort(sample(sampleValues[1]),sample(sampleValues[2:4]),sample(sampleValues[3:5]));
    geomDataResult = geomData(sample(index));
    pairDataResult = pairData(sample(index));
    contactDataResult = contactData(sample(index),sample(sampleValues[2]));
    rowTermsResult = rowTerms(sample(sampleValues[1]),sample(sampleValues[2]));
    placeResult = H.place(sample(sampleValues[1:7]),sample(sampleValues[2:15]));
    descendResult = H.descend(sample(sampleValues[1:9]),sample(sampleValues[2:4]),sample(sampleValues[3:5]),sample(sampleValues[4:6]),sample(sampleValues[5]));
    spatialResult = H.spatial(sample(sampleValues[1:7]),sample(sampleValues[2:4]),sample(sampleValues[3:11]),sample(sampleValues[4:14]));
    ascendResult = H.ascend(sample(sampleValues[1:16]),sample(sampleValues[2:17]),sample(sampleValues[3:5]),sample(sampleValues[4:6]));
    hingeResult = H.hinge(sample(sampleValues[1:3]),sample(sampleValues[2:4]),sample(sampleValues[3:5]));
    momentumResult = H.momentum(sample(sampleValues[1:10]),sample(sampleValues[2:7]));
    massResult = H.mass(sample(sampleValues[1:6]),sample(sampleValues[2:7]));
    referenceResult = H.reference(sample(sampleValues[1:3]),sample(sampleValues[2]),sample(sampleValues[3]));
    jacobianResult = H.jacobian(sample(sampleValues[1:6]),sample(sampleValues[2:4]),sample(sampleValues[3:5]),sample(sampleValues[4:12]),sample(sampleValues[5]));
    geomPoseResult = H.geomPose(sample(sampleValues[1:7]),sample(sampleValues[2:10]));
    candidateResult = H.candidate(sample(sampleValues[1:4]),sample(sampleValues[2:5]),sample(plane));
    manifoldResult = H.manifold(sample(sampleValues[1:8]),sample(sampleValues[2:9]),sample(plane),sample(regularize));
    inverseWeightResult = H.inverseWeight(sample(sampleValues[1:2]),sample(sampleValues[2]),sample(plane));
  end when;
end G1Tree;
