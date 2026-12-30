// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Firmware current and load equations adapted from NablaEngine 1.0.5,
// Copyright 2026 The NablaEngine Authors (Apache-2.0).
// https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/actuators/bam.py
model BamWalker "Four-sphere feet and 14 servos with recurrent load feedback"
  // Parameters from MuJoCo compiled microduck_spheres4.xml and BAM metadata in
  // https://github.com/sailab-ai/NablaEngine/tree/ac6f419878f4da47dfe6859a8316b5a409fbd656/fixtures/robots/microduck
  // Index 0 is the fixed world. The first link has a free base. Each
  // subsequent link has a scalar hinge and pose relative to its parent.
  final parameter Real parents[15] =
    {0,1,2,3,4,5,1,7,8,9,1,11,12,13,14};
  final parameter Real mounts[14,10] =
    {{0.006,0.0175,-0.005,0.0,-0.7071067811865475,-0.7071067811865475,0.0,0.0,0.0,1.0},
    {0.0,0.0165,0.0125,0.7071067811865475,-0.7071067811865475,0.0,0.0,0.0,0.0,1.0},
    {0.025,0.0,-0.0185,0.5,-0.5,0.5,-0.5,0.0,0.0,1.0},
    {0.022,0.0357771,-0.004,0.0,0.7071067811865475,0.7071067811865475,0.0,0.0,0.0,1.0},
    {0.0,0.042,-0.026,0.0,-1.0,0.0,0.0,0.0,0.0,1.0},
    {0.026,0.0145,0.0324215,0.0,0.0,0.7071067811865475,-0.7071067811865475,0.0,0.0,1.0},
    {0.0,-0.05,0.0,0.0,1.0,0.0,0.0,0.0,0.0,1.0},
    {0.0,0.0186931,-0.0145,0.0,0.0,-0.7071067811865475,-0.7071067811865475,0.0,0.0,1.0},
    {-0.0179,0.0,0.0145,0.7071067811865475,0.0,-0.7071067811865475,0.0,0.0,0.0,1.0},
    {0.006,-0.0175,-0.005,0.0,-0.7071067811865475,-0.7071067811865475,0.0,0.0,0.0,1.0},
    {0.0,0.0165,0.0125,0.0,0.0,0.7071067811865475,0.7071067811865475,0.0,0.0,1.0},
    {0.025,0.0,-0.0185,0.5,-0.5,0.5,-0.5,0.0,0.0,1.0},
    {-0.022,0.0357771,-0.004,0.0,1.0,0.0,0.0,0.0,0.0,1.0},
    {-0.042,0.0,-0.026,0.0,-0.7071067811865475,-0.7071067811865475,0.0,0.0,0.0,1.0}};
  final parameter Real inertias[15,11] =
    {{0.199224,-0.0226332,-0.0000270828,0.00280064,0.000145932,0.000140799,0.0000985265,0.6648656626482455,0.23838087904593022,0.23501188075535445,0.6677556611818651},
    {0.0230406,-8.8E-11,0.00099414,0.0168917,0.0000041964,0.00000341989,0.00000232413,0.9997297126018975,-0.023248693316563207,0.0,0.0},
    {0.00618934,0.014815,1.6179E-8,-0.00829992,0.00000115976,0.00000115753,3.52458E-7,0.9469398132058384,-8.245898373406998E-7,-0.32141093659820236,-2.7988294479004973E-7},
    {0.0482067,0.006766,0.0228838,0.0134531,0.0000198453,0.000019108,0.00000811799,0.6208179450026721,0.3742789668431893,-0.5836959482912539,0.3657859675955713},
    {0.0215844,-1.52E-10,0.0318937,-0.00953505,0.00000525056,0.00000458054,0.00000191378,0.8064729616239851,0.5912709718643715,0.0,0.0},
    {0.0300246,-0.00615742,-0.0137483,-0.0156585,0.0000111623,0.0000077432,0.00000590334,0.47472291535738653,0.5051819099265787,0.517426907743308,0.5016959105481289},
    {0.0368414,0.0,-0.025,0.0141665,0.0000172925,0.0000163707,0.00000312694,0.7071067811865475,0.7071067811865475,0.0,0.0},
    {0.00572,-6.533E-9,0.0116641,-0.0145,0.00000109186,9.66855E-7,5.12111E-7,1.0,0.0,0.0,0.0},
    {0.0486,-0.000166657,-0.00500964,0.0178065,0.00000965512,0.00000811788,0.0000068878,0.17448299207469564,0.6901719686512545,-0.019257699125283644,0.7020309681125992},
    {0.188766,0.00460523,0.00120047,-0.0324761,0.000321067,0.000254266,0.000149461,0.9996083711732187,0.020148807481627746,-0.019164407116101546,-0.0031393211656884587},
    {0.0230406,-8.8E-11,0.00099414,0.0168917,0.0000041964,0.00000341989,0.00000232413,0.9997297126018975,-0.023248693316563207,0.0,0.0},
    {0.00618934,0.014815,1.6212E-8,-0.00829992,0.00000115976,0.00000115753,3.52458E-7,0.9469398132058384,-8.245898373406998E-7,-0.32141093659820236,-2.7988294479004973E-7},
    {0.0482067,-0.006766,0.0228838,0.0134531,0.0000198453,0.000019108,0.00000811799,0.36578596759557125,0.5836959482912537,-0.3742789668431892,0.6208179450026718},
    {0.0215844,-0.0318937,-1.52E-10,-0.00953505,0.00000525056,0.00000458054,0.00000191378,0.5702630151404833,0.4180910111003165,0.4180910111003165,0.5702630151404833},
    {0.0300251,0.00615539,-0.0137482,-0.0156566,0.0000111622,0.00000774321,0.00000590344,0.5174239844604646,0.501652984934107,0.4746819857441136,0.5052659848255996}};
  final parameter Real joints[14,5] =
    {{-0.436332,0.523599,0.0018077432831600838,0.053010747540938416,513.0373535862063},
    {-0.383972,0.383972,0.0018077432831600838,0.053010747540938416,483.7872750768557},
    {-1.5708,1.5708,0.0018077432831600838,0.053010747540938416,495.8372792025832},
    {-1.5708,1.5708,0.0018077432831600838,0.053010747540938416,528.0809394440665},
    {-1.5708,1.5708,0.0018077432831600838,0.053010747540938416,549.3091548317054},
    {-1.5708,1.0472,0.0018077432831600838,0.053010747540938416,466.60678077872853},
    {-1.5708,1.5708,0.0018077432831600838,0.053010747540938416,498.55313258620555},
    {-2.96706,2.96706,0.0018077432831600838,0.053010747540938416,489.21400933574023},
    {-0.436332,0.436332,0.0018077432831600838,0.053010747540938416,513.2890830817922},
    {-0.523599,0.436332,0.0018077432831600838,0.053010747540938416,513.0339409190324},
    {-0.383972,0.383972,0.0018077432831600838,0.053010747540938416,483.76018670117253},
    {-1.5708,1.5708,0.0018077432831600838,0.053010747540938416,495.80983792463934},
    {-1.5708,1.5708,0.0018077432831600838,0.053010747540938416,528.0780032076808},
    {-1.5708,1.5708,0.0018077432831600838,0.053010747540938416,549.3093493519343}};
  final parameter Real contacts[8,7] =
    {{0.0103236,-0.0103644,-0.00377342,0.0125238,6,5.943024771768928,1.0},
    {0.00971195,-0.0122455,-0.0263523,0.0125834,6,5.943024771768928,1.0},
    {-0.0240868,-0.00947965,-0.00522429,0.0135276,6,5.943024771768928,1.0},
    {-0.0236589,-0.0111331,-0.024912,0.0135278,6,5.943024771768928,1.0},
    {-0.00971185,-0.0122454,-0.0263523,0.0125835,15,5.941716866438097,1.0},
    {-0.0103236,-0.0103643,-0.00377338,0.0125239,15,5.941716866438097,1.0},
    {0.0236591,-0.0111333,-0.0249121,0.0135275,15,5.941716866438097,1.0},
    {0.0240869,-0.0094798,-0.00522419,0.0135274,15,5.941716866438097,1.0}};
  final parameter Real settings[4] =
    {0.005,0.11275660024948093,1E-8,10};
  import RL = Rumoca.ReinforcementLearning;
  import Bam = Rumoca.Actuators.BamServos;
  import Quat = Rumoca.LieGroups.SO3.Quat;
  import Tracking = Rumoca.ReinforcementLearning.VelocityTracking;
  import S = Rumoca.MultiBodyLie.HingeSensitivity;
  import H = Rumoca.MultiBodyLie.HingeSteps;
  import K = Rumoca.MultiBodyLie.FusedKinematics;
  import R = Rumoca.MultiBodyLie.RootFrame;
  import P = Rumoca.MultiBodyLie.PyramidBlocks;
  import Steps = Rumoca.MultiBodyLie.PyramidSteps;
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
  constant Real stepSize = 0.005;
  constant Real home[14] = {0,-0.0872665,-0.457924,-0.00494,0.452984,0.349066,0.349066,0,0,
                             0,0.0872665,0.457924,0.00494,-0.452984};

  final parameter Real reset[23] = cat(1,{0.0,0.0,0.12,1.0,0.0,0.0,0.0},home,{7.4,0.1});

  function observe
    input Real q[21], v[20], command[3], previous[14];
    output Real observation[51];
  protected
    Real R[3,3];
  algorithm
    R := Quat.to_DCM(q[4:7]);
    observation := cat(1,command,v[4:6],-R[3,:],q[8:21]-home,0.05*v[7:20],previous);
  end observe;

  function targets
    input Real raw[14];
    output Real actionAndTarget[28];
  protected
    Real a[14];
  algorithm
    a := -ones(14) + (tanh(raw)+ones(14))*0.5*2;
    actionAndTarget := cat(1,a,home+0.5*a);
  end targets;

  function reward
    input Real q[21], v[20], command[3], action[14], previous[14];
    output Real score[2];
  protected
    Real R[3,3], error[3];
    Boolean fallen;
  algorithm
    R := Quat.to_DCM(q[4:7]);
    error := Tracking.error(transpose(R)*v[1:3],v[4:6],command);
    fallen := q[3] < 0.11812345278128612/2 or R[3,3] < 0.6;
    score[2] := if fallen then 1.0 else 0.0;
    score[1] := Tracking.flatScore(error[1:2]*error[1:2],error[3],R[3,3],v[4:5]*v[4:5],
      (action-previous)*(action-previous),0.020,fallen);
  end reward;

  function supply
    input Real previous[14], battery[2];
    output Real scale[1];
  protected
    Real voltage;
  algorithm
    voltage := battery[1]-battery[2]*sum(Bam.loadMagnitude(previous[j],true) for j in 1:14);
    scale[1] := (if voltage > 6.0 then voltage else 6.0)/7.4;
  end supply;

  function drive
    input Real x[6] "q, v, target, previous shaft torque, external torque, voltage scale";
    output Real y[3] "Smooth effort, shaft torque, dry friction bound";
  protected
    constant Real kt = 0.36601349688984386, resistance = 2.8113923539223227;
    constant Real kp = kt*7.4*(4096/(2*3.141592653589793)/(256*885))*200/resistance;
    constant Real kd = kt^2/resistance;
    Real emf, requested, limited, applied, bound;
  algorithm
    emf := kd*x[2];
    bound := (kt*7.4/resistance)*x[6];
    requested := (kp*x[6])*(x[3]-x[1]);
    limited := if requested <= emf-kt*1.75 then emf-kt*1.75 else
      if requested >= emf+kt*1.75 then emf+kt*1.75 else requested;
    applied := if limited <= -bound then -bound else if limited >= bound then bound else limited;
    y[1] := applied-(kd+0.005359668274599504)*x[2];
    y[2] := applied-emf;
    y[3] := Bam.frictionBudget(Bam.Motor(
      kt,resistance,1.75,4096/(2*3.141592653589793)/(256*885),1.0,
      0.004771183165566,0.004676345799486616,2.890372094130307,8.683259907618984,
      0.005359668274599504,8.515871897059342e-6,0.2667860954283698,
      0.08077928978935671,1.0722918395099123e-5,0.004902565732332559,0.009972471242139415),
      x[2],x[4],x[5],true);
  end drive;

  function root "Pose, motion and the three base angular axes"
    input Real q[7], v[6];
    output Real state[25];
  protected
    Real r[4];
  algorithm
    r := q[4:7]/S.quaternionLength(q[4:7]);
    state := cat(1,q[1:3],r,K.rotate(r,v[4:6]),zeros(3),{0,0,9.81},
      K.rotate(r,{1,0,0}),K.rotate(r,{0,1,0}),K.rotate(r,{0,0,1}));
  end root;

  function link "Propagate a revolute hinge from its parent"
    input Real parent[16], origin[3], mount[10], joint[2];
    output Real state[25];
  protected
    Real transform[14], pose[10], half;
  algorithm
    half := joint[1]*0.5;
    transform := cat(1,mount[1:7],{cos(half)},sin(half)*mount[8:10],mount[8:10]);
    pose := H.place(parent[1:7],transform);
    state := cat(1,pose[1:7],H.descend(parent[8:16],parent[1:3],pose[1:3],pose[8:10],joint[2]),
                 pose[8:10],H.hinge(pose[8:10],origin,pose[1:3]));
  end link;

  function child
    input Real part[16], parent[3], position[3];
    output Real contribution[16];
  algorithm
    contribution := H.ascend(zeros(16),part,parent,position);
  end child;

  function baseForce
    input Real rotation[4], wrench[6];
    output Real force[6];
  algorithm
    force := cat(1,-wrench[1:3],-R.inverseRotate(rotation,wrench[4:6]));
  end baseForce;

  function hingeForce
    input Real axis[3], moment[3];
    output Real force[1];
  algorithm
    force := {-Rumoca.LinearAlgebra.FusedProducts.dot3(axis,moment)};
  end hingeForce;

  function witness "Sphere witness against the horizontal half-space"
    input Real pose[7], shape[4];
    output Real point[4];
  protected
    Real center[3], gap;
  algorithm
    center := pose[1:3]+K.rotate(pose[4:7],shape[1:3]);
    gap := center[3]-shape[4];
    point := {center[1],center[2],gap*0.5,gap};
  end witness;

  function edges
    input Real column[6], origin[3], point[3], friction;
    output Real projected[4];
  protected
    Real localVelocity[3];
  algorithm
    localVelocity := H.jacobian(column,origin,point,{0,0,1,0,1,0,-1,0,0},1.0);
    projected := Steps.project(cat(1,localVelocity,{friction}));
  end edges;

  function terms "Signed gap and joint speed to reference acceleration and weight"
    input Real gap, speed, inverseWeight;
    output Real coefficients[2];
  protected
    Real stiffness, damping, weight;
  algorithm
    (stiffness,damping,weight) := P.positiveCoefficients({0.02,1},{0.9,0.95,0.001,0.5,2},
      gap,stepSize,inverseWeight);
    coefficients := {fma(-damping,speed,-stiffness*gap),weight};
  end terms;

  function friction "Force limit, reference and inverse regularization"
    input Real speedAndWeight[2];
    output Real coefficients[2];
  protected
    Real stiffness, damping, weight;
  algorithm
    (stiffness,damping,weight) := P.positiveCoefficients({0.01,1},{0.99,0.9999,0.001,0.5,2},
      0.0,stepSize,speedAndWeight[2]);
    coefficients := {-damping*speedAndWeight[1],weight};
  end friction;

  function row "Weight, residual and bound to cost, force, active weight and zone"
    input Real x[3];
    output Real y[4];
  protected
    Real w, r, b, transition, sign;
  algorithm
    w := x[1];
    r := x[2];
    b := x[3];
    transition := (1/w)*b;
    if b > 0 and (r <= -transition or r >= transition) then
      sign := if r <= -transition then 1.0 else -1.0;
      y := {-b*r*sign-0.5*transition*b,sign*b,0.0,if sign > 0 then 2.0 else 3.0};
    elseif b > 0 or r < 0 then
      y := {0.5*w*r*r,-w*r,w,1.0};
    else
      y := zeros(4);
    end if;
  end row;

  function integrate "Constrained implicitfast acceleration to position and velocity"
    input Real q[21], v[20], z[20];
    output Real advanced[41];
  protected
    Real after[20], p[21];
  algorithm
    for i in 1:20 loop
      after[i] := fma(stepSize,z[i],v[i]);
    end for;
    for i in 1:3 loop
      p[i] := fma(stepSize,after[i],q[i]);
    end for;
    p[4:7] := S.turn(q[4:7],after[4:6],stepSize);
    for i in 7:20 loop
      p[i+1] := fma(stepSize,after[i],q[i+1]);
    end for;
    advanced := cat(1,p,after);
  end integrate;

  function inverseWeight
    input Real material[2] "Incident inverse weight and Coulomb coefficient";
    output Real value[1];
  algorithm
    value := H.inverseWeight({material[1],0},material[2],true);
  end inverseWeight;

  function feedback
    input Real momentum, effort, dryForce;
    output Real externalTorque[1];
  algorithm
    externalTorque := {momentum-effort-dryForce};
  end feedback;

  function inertiaLoad "Symmetric matrix sensitivity of the implicit and damped solves"
    input Real i[5], j[5];
    output Real adjoint[2];
  algorithm
    adjoint[1] := i[2]*(j[1]-j[3])+(i[5]-i[4])*j[1];
    adjoint[2] := j[2]*(i[1]-i[3])+(j[5]-j[4])*i[1];
  end inertiaLoad;
  function feature
    input Real x[3] "Sample, population mean and variance";
    output Real y[2];
  algorithm
    y := RL.PolicyWindow.normalize(x[1],x[2],x[3],1e-8,10);
  end feature;

  function silu
    input Real x[1];
    output Real y[3];
  algorithm
    y := RL.ActorFit.normalizedSilu({x[1],1,0},{0,1,0});
  end silu;

  function adam
    input Real x[10] "Parameter, gradient, moments, learning rate, betas, epsilon and corrections";
    output Real y[3];
  algorithm
    y := RL.Adam.advance(x[1],x[2],x[3],x[4],x[5],x[6],x[7],x[8],x[9:10]);
  end adam;

  function correction
    input Real k[1], beta[2];
    output Real y[2];
  algorithm
    y := RL.Adam.corrections(integer(k[1]),beta[1],beta[2]);
  end correction;

  function mse
    input Real x[3] "Prediction, target and weight";
    output Real y[3];
  algorithm
    y := RL.ActorFit.objective(x[1],x[2],0,1,{x[3],0});
  end mse;

  // First-order policy and value objectives from NablaPO 7519cca
  // https://github.com/sailab-ai/NablaPO/tree/7519cca7154688844a46f1864e962f509298730f/src/nablapo/core
  function window
    input Real x[8] "Accumulator, reward, pre-reset value, termination, timeout and horizon flags";
    output Real y[5] "Next accumulator and derivatives with respect to reward and value";
  protected
    Real acc[3], rewardWeight, valueWeight;
  algorithm
    (acc,rewardWeight,valueWeight) := RL.DiscountedWindow.advance(
      x[1:3],x[4],x[5],0,0.99,x[6]>0,x[7]>0,x[8]>0,false);
    y := cat(1,acc,{rewardWeight,valueWeight});
  end window;

  function td
    input Real x[5] "Reward, bootstrap, next return, termination and reset";
    output Real y[1];
  algorithm
    y[1] := RL.ValueFit.lambdaReturn(x[1],x[2],x[3],x[4]>0,x[5]>0,0.99,0.95);
  end td;

  function project
    input Real x[4] "Action, signed loss derivative, row shrink factor and step gain";
    output Real y[2] "Clipped ascent direction and bounded regression target";
  algorithm
    y[1] := -x[2]*x[3];
    y[2] := min(1,max(-1,min(1,max(-1,x[1]))+x[4]*y[1]));
  end project;

  function combine
    input Real x[4], count[2] "Pairs of mean and variance, then running and incoming counts";
    output Real y[3];
  protected
    Real delta;
  algorithm
    delta := x[3]-x[1];
    y[3] := count[1]+count[2];
    y[1] := x[1]+delta*count[2]/y[3];
    y[2] := (x[2]*count[1]+x[4]*count[2]+delta^2*count[1]*count[2]/y[3])/y[3];
  end combine;


  input Real q[21] = zeros(21), v[20] = zeros(20), command[3] = zeros(3);
  input Real raw[14] = zeros(14), previous[14] = zeros(14);
  output Real sensor[51], act[28], result[2], voltage[1], joint[3];
  output Real rootOut[25];
  output Real linkOut[25];
  output Real partOut[16];
  output Real childOut[16];
  output Real baseOut[6];
  output Real hingeOut[1];
  output Real momentumOut[6];
  output Real massOut[1];
  output Real witnessOut[4];
  output Real edgesOut[4];
  output Real termsOut[2];
  output Real frictionOut[2];
  output Real rowOut[4];
  output Real bracketOut[6];
  output Real convergedOut[2];
  output Real pivotOut[2];
  output Real integrateOut[41];
  output Real boundOut[2];
  output Real inverseOut[1];
  output Real feedbackOut[1];
  output Real inertialoadOut[2];
  output Real fitFEATURE[2];
  output Real fitSILU[3];
  output Real fitADAM[3];
  output Real fitCORRECTION[2];
  output Real fitMSE[3];
  output Real fitWINDOW[5];
  output Real fitTD[1];
  output Real fitPROJECT[2];
  output Real fitCOMBINE[3];
equation
  fitFEATURE = feature(q[1:3]);
  fitSILU = silu(q[1:1]);
  fitADAM = adam(q[1:10]);
  fitCORRECTION = correction(q[1:1],q[2:3]);
  fitMSE = mse(q[1:3]);
  fitWINDOW = window(q[1:8]);
  fitTD = td(q[1:5]);
  fitPROJECT = project(q[1:4]);
  fitCOMBINE = combine(q[1:4],q[5:6]);
  rootOut = root(q[1:7],v[1:6]);
  linkOut = link(v[1:16],q[1:3],q[1:10],v[1:2]);
  partOut = H.spatial(q[1:7],v[1:3],v[1:9],q[1:11]);
  childOut = child(v[1:16],q[1:3],q[4:6]);
  baseOut = baseForce(q[4:7],v[1:6]);
  hingeOut = hingeForce(q[1:3],v[1:3]);
  momentumOut = H.momentum(q[1:10],v[1:6]);
  massOut = H.mass(q[1:6],v[1:6]);
  witnessOut = witness(q[1:7],v[1:4]);
  edgesOut = edges(v[1:6],q[1:3],q[4:6],v[1]);
  termsOut = terms(q[1],v[1],q[2]);
  frictionOut = friction(v[1:2]);
  rowOut = row(v[1:3]);
  bracketOut = Steps.bracket(v[1:10]);
  convergedOut = Steps.converged(v[1:5]);
  pivotOut = Rumoca.LinearAlgebra.ColumnCholesky.pivot(v[1:1]);
  integrateOut = integrate(q,v,v);
  boundOut = H.limit(q[8],v[1:2]);
  inverseOut = inverseWeight(v[1:2]);
  feedbackOut = feedback(q[1],q[2],v[1]);
  inertialoadOut = inertiaLoad(q[1:5],v[1:5]);
  sensor = observe(q,v,command,previous);
  act = targets(raw);
  result = reward(q,v,command,raw,previous);
  voltage = supply(previous,v[1:2]);
  joint = drive(v[1:6]);
end BamWalker;
