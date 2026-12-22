package WalkingBench "Matched rigid-tree and sphere/plane walking replay fixture"
  import Tree = Rumoca.MultiBodyLie.Math;
  import Quat = Rumoca.LieGroups.SO3.Quat;
  import Integration = Rumoca.MultiBodyLie.Integration;
  import Contact = Rumoca.Collision.PyramidalContact;
  import TreeInertia = Rumoca.MultiBodyLie.TreeInertia;
  import NativeBLAS = Rumoca.Benchmarks.MuJoCo.Native.BLAS;
  import NativePrimal = Rumoca.Benchmarks.MuJoCo.Native.Primal;
  import NativeRigidBody = Rumoca.Benchmarks.MuJoCo.Native.RigidBody;

  constant Integer bodies = 15;
  constant Integer hinges = 14;
  constant Integer dofs = 20;
  constant Integer positions = 21;
  constant Integer slots = 8;
  constant Integer rows = 32;
  constant Integer parent[bodies] = {0,1,2,3,4,5,1,7,8,9,1,11,12,13,14};
  constant Real offsets[hinges,3] = {{0.006,0.0175,-0.005},{0.0,0.0165,0.0125},{0.025,0.0,-0.0185},{0.022,0.0357771,-0.004},{-0.0,0.042,-0.026},{0.026,0.0145,0.0324215},{-0.0,-0.05,0.0},{-0.0,0.0186931,-0.0145},{-0.0179,0.0,0.0145},{0.006,-0.0175,-0.005},{-0.0,0.0165,0.0125},{0.025,0.0,-0.0185},{-0.022,0.0357771,-0.004},{-0.042,0.0,-0.026}};
  constant Real mounts[hinges,3,3] = {{{0.0,0.9999999999999998,0.0},{0.9999999999999998,0.0,0.0},{0.0,0.0,-0.9999999999999998}},{{0.9999999999999998,0.0,0.0},{-0.0,0.0,0.9999999999999998},{0.0,-0.9999999999999998,0.0}},{{0.0,0.0,1.0},{-1.0,0.0,0.0},{0.0,-1.0,0.0}},{{0.0,0.9999999999999998,0.0},{0.9999999999999998,0.0,0.0},{0.0,0.0,-0.9999999999999998}},{{1.0,0.0,-0.0},{0.0,-1.0,0.0},{0.0,-0.0,-1.0}},{{-0.9999999999999998,0.0,0.0},{0.0,0.0,-0.9999999999999998},{-0.0,-0.9999999999999998,0.0}},{{1.0,0.0,-0.0},{-0.0,-1.0,0.0},{0.0,0.0,-1.0}},{{-0.9999999999999998,0.0,0.0},{0.0,0.0,0.9999999999999998},{0.0,0.9999999999999998,0.0}},{{0.0,0.0,-0.9999999999999998},{-0.0,0.9999999999999998,0.0},{0.9999999999999998,0.0,0.0}},{{0.0,0.9999999999999998,-0.0},{0.9999999999999998,0.0,0.0},{0.0,-0.0,-0.9999999999999998}},{{-0.9999999999999998,0.0,0.0},{0.0,0.0,0.9999999999999998},{0.0,0.9999999999999998,0.0}},{{0.0,0.0,1.0},{-1.0,0.0,0.0},{0.0,-1.0,0.0}},{{1.0,0.0,-0.0},{-0.0,-1.0,0.0},{0.0,0.0,-1.0}},{{0.0,0.9999999999999998,-0.0},{0.9999999999999998,0.0,0.0},{0.0,-0.0,-0.9999999999999998}}};
  constant Real axes[hinges,3] = {{0.0,0.0,1.0},{0.0,0.0,1.0},{0.0,0.0,1.0},{0.0,0.0,1.0},{0.0,0.0,1.0},{0.0,0.0,1.0},{0.0,0.0,1.0},{0.0,0.0,1.0},{0.0,0.0,1.0},{0.0,0.0,1.0},{0.0,0.0,1.0},{0.0,0.0,1.0},{0.0,0.0,1.0},{0.0,0.0,1.0}};
  constant Real masses[bodies] = {0.199224,0.0230406,0.00618934,0.0482067,0.0215844,0.0300246,0.0368414,0.00572,0.0486,0.188766,0.0230406,0.00618934,0.0482067,0.0215844,0.0300251};
  constant Real centers[bodies,3] = {{-0.0226332,-2.70828e-05,0.00280064},{-8.8e-11,0.00099414,0.0168917},{0.014815,1.6179e-08,-0.00829992},{0.006766,0.0228838,0.0134531},{-1.52e-10,0.0318937,-0.00953505},{-0.00615742,-0.0137483,-0.0156585},{-0.0,-0.025,0.0141665},{-6.533e-09,0.0116641,-0.0145},{-0.000166657,-0.00500964,0.0178065},{0.00460523,0.00120047,-0.0324761},{-8.8e-11,0.00099414,0.0168917},{0.014815,1.6212e-08,-0.00829992},{-0.006766,0.0228838,0.0134531},{-0.0318937,-1.52e-10,-0.00953505},{0.00615539,-0.0137482,-0.0156566}};
  constant Real moments[bodies,3,3] = {{{0.00012397500000000064,7.165100000000564e-08,-2.0691500000000095e-05},{7.165100000000565e-08,0.0001459310000000007,1.324290000000016e-07},{-2.0691500000000095e-05,1.3242900000000156e-07,0.00011535100000000056}},{{4.1964e-06,0.0,0.0},{0.0,3.4175199999999996e-06,-5.088099999999997e-08},{0.0,-5.0880999999999964e-08,2.3265000000000005e-06}},{{8.606259999999999e-07,9.999999999837318e-13,3.8988199999999994e-07},{9.99999999983748e-13,1.1575299999999995e-06,-9.999999999788374e-13},{3.898819999999999e-07,-9.999999999788443e-13,6.515879999999999e-07}},{{1.687530000000012e-05,-4.418520000000042e-06,2.2798200000000168e-07},{-4.418520000000043e-06,1.036910000000009e-05,3.8929800000000346e-07},{2.279820000000019e-07,3.892980000000035e-07,1.9826900000000157e-05}},{{5.250560000000022e-06,-1.0000000000000406e-12,1.1213704367260533e-26},{-1.0000000000000406e-12,2.155070000000009e-06,7.650050000000035e-07},{1.1208081581706088e-26,7.650050000000033e-07,4.339250000000016e-06}},{{5.915250000000046e-06,-2.0535400000000185e-07,8.218000000000085e-08},{-2.0535400000000183e-07,1.1153400000000092e-05,5.672200000000082e-08},{8.218000000000086e-08,5.6722000000000804e-08,7.740160000000062e-06}},{{1.729250000000005e-05,0.0,0.0},{0.0,3.1269400000000084e-06,0.0},{0.0,0.0,1.637070000000004e-05}},{{1.09186e-06,0.0,0.0},{0.0,9.66855e-07,0.0},{0.0,0.0,5.12111e-07}},{{6.979030000000057e-06,3.2165700000000334e-07,-3.47969999999997e-08},{3.2165700000000297e-07,8.102930000000065e-06,3.4295000000000295e-07},{-3.479699999999966e-08,3.429500000000029e-07,9.578840000000081e-06}},{{0.00032081200000000023,-6.322890000000012e-07,6.571540000000023e-06},{-6.322890000000015e-07,0.0002541000000000001,4.18475e-06},{6.571540000000021e-06,4.184749999999999e-06,0.0001498820000000001}},{{4.1964e-06,0.0,0.0},{0.0,3.4175199999999996e-06,-5.088099999999997e-08},{0.0,-5.0880999999999964e-08,2.3265000000000005e-06}},{{8.606259999999999e-07,9.999999999837318e-13,3.8988199999999994e-07},{9.99999999983748e-13,1.1575299999999995e-06,-9.999999999788374e-13},{3.898819999999999e-07,-9.999999999788443e-13,6.515879999999999e-07}},{{1.687530000000012e-05,4.418520000000042e-06,-2.2798200000000168e-07},{4.418520000000043e-06,1.036910000000009e-05,3.8929800000000346e-07},{-2.279820000000019e-07,3.892980000000035e-07,1.9826900000000157e-05}},{{2.1550700000000143e-06,9.999999997247383e-13,-7.650050000000051e-07},{9.999999997247383e-13,5.2505600000000355e-06,2.5612586857756666e-22},{-7.650050000000049e-07,2.561258604907579e-22,4.339250000000027e-06}},{{5.915340000000051e-06,2.0487700000000158e-07,-8.246700000000036e-08},{2.0487700000000152e-07,1.1153400000000097e-05,5.701700000000036e-08},{-8.246700000000035e-08,5.7017000000000344e-08,7.740150000000067e-06}}};
  constant Real armature[hinges] = {0.001573222677933975,0.001573222677933975,0.001573222677933975,0.001573222677933975,0.001573222677933975,0.001573222677933975,0.001573222677933975,0.001573222677933975,0.001573222677933975,0.001573222677933975,0.001573222677933975,0.001573222677933975,0.001573222677933975,0.001573222677933975};
  constant Real damping[dofs] = {0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0,0.0};
  constant Real gravity[3] = {0.0,0.0,-9.80665};
  constant Real weight[bodies+1] = {0.0,1.7360129886480937,2.0675974469992076,2.382693643134509,3.2855298616110686,4.499572393111037,6.143488757168015,1.7956209568970607,2.1613544707688486,2.7028104512161484,2.763291041362113,2.066510330771813,2.3808257318506434,3.2828593945329456,4.498060096990299,6.1423514419697405};
  constant Real planeHeight = 0.0;
  constant Integer sphereBody[slots] = {6,6,6,6,15,15,15,15};
  constant Real sphereOffset[slots,3] = {{0.035,-0.0238146,-0.0340852},{0.035,-0.0238146,0.0059148},{-0.035,-0.0238146,-0.0340852},{-0.035,-0.0238146,0.0059148},{-0.035,-0.0238146,0.0059148},{-0.035,-0.0238146,-0.0340852},{0.035,-0.0238146,0.0059148},{0.035,-0.0238146,-0.0340852}};
  constant Real sphereRadius[slots] = {0.003,0.003,0.003,0.003,0.003,0.003,0.003,0.003};
  constant Real friction[slots,5] = {{0.8,0.8,0.0,0.0,0.0},{0.8,0.8,0.0,0.0,0.0},{0.8,0.8,0.0,0.0,0.0},{0.8,0.8,0.0,0.0,0.0},{0.8,0.8,0.0,0.0,0.0},{0.8,0.8,0.0,0.0,0.0},{0.8,0.8,0.0,0.0,0.0},{0.8,0.8,0.0,0.0,0.0}};
  constant Real reference[slots,2] = {{0.02,1.0},{0.02,1.0},{0.02,1.0},{0.02,1.0},{0.02,1.0},{0.02,1.0},{0.02,1.0},{0.02,1.0}};
  constant Real impedance[slots,5] = {{0.9,0.95,0.001,0.5,2.0},{0.9,0.95,0.001,0.5,2.0},{0.9,0.95,0.001,0.5,2.0},{0.9,0.95,0.001,0.5,2.0},{0.9,0.95,0.001,0.5,2.0},{0.9,0.95,0.001,0.5,2.0},{0.9,0.95,0.001,0.5,2.0},{0.9,0.95,0.001,0.5,2.0}};
  constant Real impedanceRatio = 1.0;
  constant Real step = 0.005;
  constant Real scaledTolerance = 1e-13;
  constant Real lineTolerance = 1e-13;
  constant Integer iterations = 24;

  constant Real inertia[bodies,6,6] = {
    Tree.spatialInertia(masses[i], centers[i,:], moments[i,:,:]) for i in 1:bodies};
  constant Integer contactParent[bodies+1] = cat(1,{0},parent + fill(1,bodies));
  constant Integer firstDof[bodies+1] = cat(1,{0,1},7:dofs);
  constant Integer dofCount[bodies+1] = cat(1,{0,6},fill(1,hinges));
  constant Integer bodyJoint[bodies+1] = cat(1,{0,0},1:hinges);
  constant Real frame[3,3] = {{0,0,1},{0,1,0},{-1,0,0}};


  constant Integer massStart[dofs + 1] = {1,2,4,7,11,16,22,29,37,46,56,67,74,82,91,101,108,116,125,135,146};
  constant Integer massEntries = 145;
  constant Integer massColumn[massEntries] = {1,1,2,1,2,3,1,2,3,4,1,2,3,4,5,1,2,3,4,5,6,1,2,3,4,5,6,7,1,2,3,4,5,6,7,8,1,2,3,4,5,6,7,8,9,1,2,3,4,5,6,7,8,9,10,1,2,3,4,5,6,7,8,9,10,11,1,2,3,4,5,6,12,1,2,3,4,5,6,12,13,1,2,3,4,5,6,12,13,14,1,2,3,4,5,6,12,13,14,15,1,2,3,4,5,6,16,1,2,3,4,5,6,16,17,1,2,3,4,5,6,16,17,18,1,2,3,4,5,6,16,17,18,19,1,2,3,4,5,6,16,17,18,19,20};
  constant Integer massEnd[dofs] = {1,3,6,10,15,21,28,36,45,55,66,73,81,90,100,107,115,124,134,145};
  constant Integer massRow[massEntries] = TreeInertia.rowIndices(massStart, massEntries);

  function denseMass "Symmetric generalized inertia from its packed lower triangle"
    input Real packed[massEntries];
    output Real mass[dofs,dofs];
  algorithm
    mass := zeros(dofs,dofs);
    for k in 1:massEntries loop
      mass[massRow[k],massColumn[k]] := packed[k];
      mass[massColumn[k],massRow[k]] := packed[k];
    end for;
  end denseMass;

  function nativeNewton
    input Real packedMass[145], packedFactor[145], inverseDiagonal[20];
    input Integer massColumn[145], massEnd[20];
    input Real jacobian[32,20], free[20], force[20], warm[20];
    input Real target[32], nativeResidual[32], inverseRegularization[32], regularization[32];
    input Integer activeRows;
    output Real acceleration[20], multiplier[32], nativeForce[20];
    output Integer acceptedIterations;
  algorithm
    (acceleration, multiplier, nativeForce, acceptedIterations, ) := NativePrimal.solve(
      packedMass, massColumn, massEnd, packedFactor, inverseDiagonal,
      jacobian, free, force, warm, target, nativeResidual, inverseRegularization,
      regularization, 1e-13, 1e-13, 24, 56, true, activeRows = activeRows, sweepCapacity = 24);
  end nativeNewton;

  function walkingDynamics "Calculate accelerations from the current state and motor effort"
    input Real q[positions];
    input Real v[dofs];
    input Real effort[hinges];
    input Real warm[dofs];
    output Real acceleration[dofs];
    output Real packedMass[massEntries];
    output Real force[dofs];
    output Integer count;
    output Boolean converged;
  protected
    Real origin[bodies,3];
    Real rotation[bodies,3,3];
    Real axis[hinges,3];
    Real center[3];
    Real distance;
    Real gap[slots];
    Real point[slots,3];
    Integer pair[slots,2];
    Real contactFriction[slots,5];
    Real contactReference[slots,2];
    Real contactImpedance[slots,5];
    Real bias[dofs];
    Real free[dofs];
    Real packedFactor[massEntries], inverseDiagonal[dofs];
    Real nativeInverseRegularization[rows], nativeResidual[rows], nativeForce[dofs];
    Integer acceptedIterations;
    Real jacobian[rows,dofs];
    Real target[rows];
    Real regularization[rows];
    Real frictionLimit[rows];
    Real rowCount;
    Real multiplier[rows];
  algorithm
    (origin,rotation) := Tree.revoluteTreePose(parent,offsets,mounts,
      axes,q[8:positions],q[1:3],Quat.to_DCM(q[4:7]),
      {Tree.axisRotation(axes[i,:],q[7+i]) for i in 1:hinges});
    axis := {rotation[i+1,:,:] * axes[i,:] for i in 1:hinges};
    (packedMass,bias) := Rumoca.MultiBodyLie.CenterOfMassFrame.packedMassAndBias(parent,
      origin,rotation,axis,inertia,armature,v,gravity,massRow,massColumn);
    force := cat(1,zeros(6),effort) - bias - damping .* v;
    (packedFactor, inverseDiagonal, free) :=
      NativeRigidBody.smoothAcceleration(packedMass, massStart, massColumn, force);
    count := 0;
    gap := zeros(slots);
    point := zeros(slots,3);
    pair := fill(1,slots,2);
    contactFriction := zeros(slots,5);
    contactReference := zeros(slots,2);
    contactImpedance := zeros(slots,5);
    for i in 1:slots loop
      center := origin[sphereBody[i],:] + rotation[sphereBody[i],:,:] * sphereOffset[i,:];
      distance := center[3] - sphereRadius[i] - planeHeight;
      if distance < 0 then
        count := count + 1;
        gap[count] := distance;
        point[count,:] := {center[1],center[2],planeHeight + 0.5*distance};
        pair[count,2] := 1 + sphereBody[i];
        contactFriction[count,:] := friction[i,:];
        contactReference[count,:] := reference[i,:];
        contactImpedance[count,:] := impedance[i,:];
      end if;
    end for;
    if count == 0 then
      acceleration := free;
      converged := true;
      return;
    end if;
    (jacobian,target,regularization,frictionLimit,rowCount) := Contact.assemble(
      rows,contactParent,firstDof,dofCount,bodyJoint,
      cat(1,zeros(1,3),origin),cat(1,{identity(3)},rotation),weight,origin[2:bodies,:],
      axis,v,zeros(dofs),zeros(dofs),zeros(dofs,2),zeros(dofs,5),count,pair,
      fill(3,slots),point,{frame for i in 1:slots},contactFriction,gap,
      contactReference,contactImpedance,impedanceRatio,step,enableJointLimits=false);
    nativeInverseRegularization :=
      {if i <= integer(rowCount) then 1.0/regularization[i] else 0.0 for i in 1:rows};
    nativeResidual := NativeBLAS.residual(jacobian, free, target, integer(rowCount));
    (acceleration, multiplier, nativeForce, acceptedIterations) := nativeNewton(
      packedMass, packedFactor, inverseDiagonal, massColumn, massEnd,
      jacobian, free, force, warm, target, nativeResidual, nativeInverseRegularization,
      regularization, integer(rowCount));
    force := force + nativeForce;
    converged := acceptedIterations < iterations;
  end walkingDynamics;

  model ContinuousPlant "Continuous rigid-body dynamics with a replaceable constraint solver"
    parameter Real initialPosition[positions] = cat(1,zeros(3),{1},zeros(positions-4));
    parameter Real initialVelocity[dofs] = zeros(dofs);
    input Real effort[hinges];
    input Real warm[dofs];
    output Real q[positions](start=initialPosition, each fixed=true);
    output Real v[dofs](start=initialVelocity, each fixed=true);
    output Real acceleration[dofs];
    output Integer count;
    output Boolean converged;
  protected
    Real packedMass[massEntries];
    Real force[dofs];
  equation
    (acceleration,packedMass,force,count,converged) =
      walkingDynamics(q,v,effort,warm);
    der(q[1:3]) = v[1:3];
    der(q[4:7]) = 0.5*Quat.product(q[4:7],cat(1,{0},v[4:6]));
    der(q[8:positions]) = v[7:dofs];
    der(v) = acceleration;
  end ContinuousPlant;

  function walkingEulerStep "Apply the selected explicit Euler configuration to this fixture"
    input Real q[positions];
    input Real v[dofs];
    input Real effort[hinges];
    input Real warm[dofs];
    output Real nextQ[positions];
    output Real nextV[dofs];
    output Real acceleration[dofs];
    output Integer count;
    output Boolean converged;
  protected
    Real packedMass[massEntries];
    Real force[dofs];
  algorithm
    (acceleration,packedMass,force,count,converged) := walkingDynamics(q,v,effort,warm);
    nextV := if max(damping) == 0 then v + step*acceleration
      else Integration.dampedVelocity(denseMass(packedMass),v,force,damping,step,solveAccelerationFirst=true);
    nextQ := Integration.floatingPositionStep(q,nextV,step);
  end walkingEulerStep;

  function packedEulerStep "Return one contiguous replay record"
    input Real q[positions];
    input Real v[dofs];
    input Real effort[hinges];
    input Real warm[dofs];
    output Real result[positions+2*dofs+2];
  protected
    Real nextQ[positions];
    Real nextV[dofs];
    Real acceleration[dofs];
    Integer count;
    Boolean converged;
  algorithm
    (nextQ,nextV,acceleration,count,converged) :=
      walkingEulerStep(q,v,effort,warm);
    result := cat(1,nextQ,nextV,acceleration,{count,if converged then 1 else 0});
  end packedEulerStep;

  model EulerProbe "FMI evaluation with one replay record"
    input Real q[positions];
    input Real v[dofs];
    input Real effort[hinges];
    input Real warm[dofs];
    output Real result[positions+2*dofs+2];
  equation
    result = packedEulerStep(q,v,effort,warm);
  end EulerProbe;
end WalkingBench;
