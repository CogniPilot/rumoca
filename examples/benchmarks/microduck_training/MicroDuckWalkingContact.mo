// SPDX-License-Identifier: Apache-2.0
// Flat walking specialization of MuJoCo Warp 4.1.0 plane-convex contact,
// constraint assembly and Newton line search.
// collision_primitive.py, constraint.py and solver.py
// Copyright 2025 The Newton Developers
// collision_core.py and sort.py
// Copyright 2026 The Newton Developers
// Copyright 2026 CogniPilot Foundation.
model MicroDuckWalkingContact "Flat walking contact for the two Pollen sole meshes"
  import Arithmetic = Rumoca.Benchmarks.MuJoCo.Warp.NewtonArithmetic;
  import Stages = Rumoca.Benchmarks.MuJoCo.Warp.NewtonStages;
  import Line = Rumoca.Benchmarks.MuJoCo.Warp.NewtonLine;
  import Hessian = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckWalkingHessian;
  import Integration = Rumoca.Benchmarks.MuJoCo.Warp.Integration;
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;
  import Layout = Rumoca.Benchmarks.MuJoCo.Examples.MicroDuckLayout;
  import Rigid = Rumoca.Benchmarks.MuJoCo.Warp.RigidBody;
  import Rows = Rumoca.Benchmarks.MuJoCo.Warp.ContactRows;
  import Spatial = Rumoca.Benchmarks.MuJoCo.Examples.WarpFrameEulerCuda;
  import Rumoca.Benchmarks.MuJoCo.Warp.ContactMaterial.implicitPair;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function projection
    input Real a[3], b[3];
    output Real value;
  algorithm
    value := fusedMultiplyAdd(a[3], b[3], fusedMultiplyAdd(a[1], b[1], a[2]*b[2]));
  end projection;

  function support
    input Real rotation[3,3], vertex[64,3];
    input Integer neighbor[64,9] "One-based vertex indices in hull traversal order, padded with zero";
    output Integer anchor;
  protected
    Real direction[3], best, candidate;
    Integer previousVertex, adjacent;
  algorithm
    direction := -rotation[3,:];
    anchor := 1;
    best := projection(direction, vertex[1,:]);
    // Every move strictly increases support, so no vertex can be visited twice.
    for step in 1:64 loop
      previousVertex := anchor;
      for edge in 1:9 loop
        adjacent := neighbor[previousVertex,edge];
        if adjacent == 0 then
          break;
        end if;
        candidate := projection(direction, vertex[adjacent,:]);
        if candidate > best then
          best := candidate;
          anchor := adjacent;
        end if;
      end for;
      if anchor == previousVertex then
        break;
      end if;
    end for;
  end support;

  function incidentFace
    input Real rotation[3,3], normal[9,3];
    input Integer count;
    output Integer face;
  protected
    Real best, candidate;
  algorithm
    best := 1;
    face := 0;
    for i in 1:9 loop
      if i > count then
        break;
      end if;
      candidate := projection(normal[i,:], rotation[3,:]);
      if candidate < best then
        best := candidate;
        face := i;
      end if;
    end for;
  end incidentFace;

  function precedes
    input Real a[5], b[5] "Distance, position, zero-based collision ID";
    output Boolean before;
  algorithm
    before := if a[2] <> b[2] then a[2] < b[2]
      elseif a[3] <> b[3] then a[3] < b[3]
      elseif a[4] <> b[4] then a[4] < b[4]
      elseif a[1] <> b[1] then a[1] < b[1]
      else a[5] < b[5];
  end precedes;

  function planeFace
    input Real origin[3], rotation[3,3], vertex[4,3];
    input Integer count "Triangular or quadrilateral face, beginning at the support vertex";
    input Real margin, gap;
    output Real contacts[4,14] "Distance, position, ID (-1 if absent), and contact frame";
  protected
    Real point[3], candidate[5];
    Integer id, sizeUsed, slot;
  algorithm
    contacts := zeros(4,14);
    contacts[:,5] := fill(-1,4);
    id := 0;
    sizeUsed := 0;
    for i in 1:4 loop
      if i > count then
        break;
      end if;
      for axis in 1:3 loop
        point[axis] := origin[axis] + projection(rotation[axis,:], vertex[i,:]);
      end for;
      if i == 1 or point[3] - origin[3] <= 0 then
        if point[3] < margin + gap then
          candidate := {point[3],point[1],point[2],0.5*point[3],id};
          slot := sizeUsed + 1;
          for j in 1:3 loop
            if slot <= 1 then
              break;
            end if;
            if not precedes(candidate, contacts[slot-1,1:5]) then
              break;
            end if;
            contacts[slot,1:5] := contacts[slot-1,1:5];
            slot := slot - 1;
          end for;
          contacts[slot,1:5] := candidate;
          sizeUsed := sizeUsed + 1;
        end if;
        id := id + 1;
      end if;
    end for;
    for i in 1:4 loop
      contacts[i,6:14] := {0,0,1, 0,1,0, -1,0,0};
    end for;
  end planeFace;

  function spatialState "The fixed floor is the first body of the compact dynamic tree"
    input Real position[17,3], orientation[17,4], anchor[16,3], axis[16,3];
    input Real localCenter[17,3], localRotation[17,4], mass[17], subtreeMass[17], inertia[17,3];
    output Real state[21,26] "Motion axes, then body centers, rotations, subtree centers and inertias";
  protected
    Real center[17,3], rotation[17,4], subtree[17,3], axes[21,6], bodyInertia[17,10];
  algorithm
    for i in 1:17 loop
      center[i,:] := Frames.transformPoint(position[i,:], orientation[i,:], localCenter[i,:]);
      rotation[i,:] := Frames.multiplyQuaternion(orientation[i,:], localRotation[i,:]);
    end for;
    (subtree,axes,bodyInertia) := Spatial.evaluateSpatial(center,rotation,orientation,anchor,
      axis,mass,subtreeMass,inertia);
    state := zeros(21,26);
    state[:,1:6] := axes;
    state[1:17,7:9] := center;
    state[1:17,10:13] := rotation;
    state[1:17,14:16] := subtree;
    state[1:17,17:26] := bodyInertia;
  end spatialState;

  function dynamics
    input Real state[21,26], velocity[21], armature[21], damping[21], gravity[3];
    input Real control[15], controlRange[15,2], forceRange[15,2], applied[21];
    output Real values[219] "Packed lower inertia, bias, actuator and smooth generalized forces";
  protected
    Real axes[21,6], inertia[17,10], bodyVelocity[17,6], axisRate[21,6];
    Real acceleration[17,6], wrench[17,6], bias[21], passive[21], actuator[21], clipped;
  algorithm
    axes := state[:,1:6];
    inertia := state[1:17,17:26];
    (bodyVelocity,axisRate) := Rigid.velocityKinematics(axes,velocity,Layout.bodyParent,
      Layout.bodyFirstJoint,Layout.bodyJointCount,Layout.jointType,Layout.velocityStart);
    acceleration := Rigid.bodyBiasAcceleration(axisRate,velocity,Layout.bodyParent,
      Layout.bodyFirstAxis,Layout.bodyAxisCount,gravity);
    wrench := Rigid.bodyBiasWrench(inertia,bodyVelocity,acceleration);
    bias := Rigid.generalizedBias(wrench,Layout.subtreeSize,axes,Layout.axisBody);
    passive := Rigid.linearDamping(velocity,damping);
    actuator := zeros(21);
    for i in 1:15 loop
      clipped := max(controlRange[i,1], min(controlRange[i,2], control[i]));
      actuator[6+i] := max(forceRange[i,1], min(forceRange[i,2], clipped));
    end for;
    values[1:156] := Rigid.packedInertia(inertia,Layout.subtreeSize,axes,Layout.axisBody,
      armature,Layout.packedStart,Layout.massColumn);
    values[157:177] := bias;
    values[178:198] := actuator;
    values[199:219] := Rigid.smoothForce(passive,bias,actuator,applied);
  end dynamics;

  function walkingRows "Dense velocity, reference, inverse regularization and friction after J"
    input Real state[21,26], position[22], velocity[21], samples[8,14], pair[2,14];
    input Real bodyWeight[17,2], dry[21], dofWeight[21];
    input Real dryRef[21,2], dryImp[21,5], stopRef[16,2], stopImp[16,5];
    input Real bounds[16,2], safety[16], inverseSqrtRatio, stepSize;
    output Real rows[64,28];
  protected
    Integer row, joint, foot, count, bodies[8,2];
    Boolean active[8];
    Real distance, signJ, parameters[3], point[8,3], frame[8,3,3], friction[8,5];
    Real reference[8,2], impedance[8,5], jacobian[32,24], speed[32], aref[32], weight[32];
  algorithm
    rows := zeros(64,28);
    row := 0;
    for axis in 7:21 loop
      assert(dry[axis] > 0, "Walking profile requires friction on every hinge");
      row := row + 1;
      parameters := Rows.stiffnessDampingImpedance(dryRef[axis,:],dryImp[axis,:],0,stepSize,true);
      rows[row,axis] := 1;
      rows[row,25] := velocity[axis];
      rows[row,26] := 0 - parameters[2]*velocity[axis];
      rows[row,27] := 1/max(dofWeight[axis]*(1-parameters[3])/parameters[3],1e-15);
      rows[row,28] := dry[axis];
    end for;
    for axis in 7:21 loop
      joint := axis - 5;
      for side in 1:2 loop
        signJ := if side == 1 then 1 else -1;
        distance := signJ*(position[axis+1]-bounds[joint,side])-safety[joint];
        if distance < 0 then
          row := row + 1;
          parameters := Rows.stiffnessDampingImpedance(stopRef[joint,:],stopImp[joint,:],
            distance,stepSize,true);
          rows[row,axis] := signJ;
          rows[row,25] := signJ*velocity[axis];
          rows[row,26] := fusedMultiplyAdd(-parameters[1]*parameters[3],distance,
            -parameters[2]*rows[row,25]);
          rows[row,27] := 1/max(dofWeight[axis]*(1-parameters[3])/parameters[3],1e-15);
        end if;
      end for;
    end for;
    for i in 1:8 loop
      foot := if i <= 4 then 1 else 2;
      bodies[i,1] := 1;
      bodies[i,2] := if foot == 1 then 7 else 17;
      active[i] := samples[i,5] >= 0;
      point[i,:] := samples[i,2:4];
      frame[i,1,:] := samples[i,6:8];
      frame[i,2,:] := samples[i,9:11];
      frame[i,3,:] := samples[i,12:14];
      friction[i,:] := pair[foot,2:6];
      reference[i,:] := pair[foot,7:8];
      impedance[i,:] := pair[foot,9:13];
    end for;
    (jacobian,speed,aref,weight,count,,) := Rows.assemble(state[1:17,14:16], Layout.bodyRoot,
      state[:,1:6],Layout.bodyAffects,velocity,bodyWeight[:,1],bodies,active,fill(3,8),
      point,frame,samples[:,1],zeros(8),friction,reference,impedance,inverseSqrtRatio,
      stepSize,true,32,24);
    for i in 1:32 loop
      if i > count then
        break;
      end if;
      row := row + 1;
      rows[row,1:24] := jacobian[i,:];
      rows[row,25] := speed[i];
      rows[row,26] := aref[i];
      rows[row,27] := weight[i];
    end for;
  end walkingRows;

  input Real bodyPosition[3] = zeros(3), bodyOrientation[4] = {1,0,0,0};
  input Real localPosition[3] = zeros(3), localOrientation[4] = {1,0,0,0};
  input Real localAnchor[3] = zeros(3), localAxis[3] = {0,0,1};
  input Real q[7] = zeros(7), referencePosition = 0;
  input Integer kind = -1;
  output Real frame[13] = Frames.bodyFrame(bodyPosition, bodyOrientation, localPosition, localOrientation,
    localAnchor, localAxis, q, referencePosition, kind);
  output Real position[3] = Frames.transformPoint(bodyPosition, bodyOrientation, localPosition);
  output Real orientation[4] = Frames.multiplyQuaternion(bodyOrientation, localOrientation);
  output Real rotation[3,3] = Frames.rotationMatrix(orientation);
  input Real vertex[64,3] = zeros(64,3), normals[9,3] = zeros(9,3);
  input Integer neighbor[64,9] = fill(0,64,9), faceCount = 1, vertexCount = 3;
  output Integer anchor = support(rotation, vertex, neighbor);
  output Integer face = incidentFace(rotation, normals, faceCount);
  input Real corners[4,3] = zeros(4,3), margin = 0, gap = 0;
  output Real contacts[4,14] = planeFace(position, rotation, corners, vertexCount, margin, gap);
  input Integer priority[2] = {0,1}, dimensions[2] = {3,3};
  input Real friction[2,3] = ones(2,3), reference[2,2] = ones(2,2);
  input Real impedance[2,5] = ones(2,5), adhesion[2] = zeros(2);
  output Real material[14] = implicitPair(priority, dimensions, friction, reference, impedance, adhesion);
  input Real positions[17,3] = zeros(17,3), orientations[17,4] = zeros(17,4);
  input Real anchors[16,3] = zeros(16,3), axes[16,3] = zeros(16,3);
  input Real localCenters[17,3] = zeros(17,3), localRotations[17,4] = zeros(17,4);
  input Real masses[17] = ones(17), subtreeMass[17] = ones(17), inertia[17,3] = ones(17,3);
  output Real spatial[21,26] = spatialState(positions,orientations,anchors,axes,
    localCenters,localRotations,masses,subtreeMass,inertia);
  input Real velocity[21] = zeros(21), armature[21] = zeros(21), damping[21] = zeros(21);
  input Real gravity[3] = {0,0,-9.81}, control[15] = zeros(15), applied[21] = zeros(21);
  input Real controlRange[15,2] = zeros(15,2), forceRange[15,2] = zeros(15,2);
  output Real smooth[219] = dynamics(spatial,velocity,armature,damping,gravity,control,
    controlRange,forceRange,applied);
  input Real configuration[22] = zeros(22), samples[8,14] = zeros(8,14), pair[2,14] = ones(2,14);
  input Real bodyWeight[17,2] = ones(17,2), dry[21] = ones(21), dofWeight[21] = ones(21);
  input Real dryRef[21,2] = ones(21,2), dryImp[21,5] = ones(21,5);
  input Real stopRef[16,2] = ones(16,2), stopImp[16,5] = ones(16,5);
  input Real bounds[16,2] = zeros(16,2), safety[16] = zeros(16), inverseSqrtRatio = 1, stepSize = 0.005;
  output Real rows[64,28] = walkingRows(spatial,configuration,velocity,samples,pair,
    bodyWeight,dry,dofWeight,dryRef,dryImp,stopRef,stopImp,bounds,safety,inverseSqrtRatio,stepSize);

  // Warp's dense walking specialization rounds the reciprocal before the FMA.
  package WalkingNewton
    import Cuda = Rumoca.Benchmarks.MuJoCo.Warp.Cuda;
    function bracket
      input Real base, numerator, denominator;
      output Real difference;
    algorithm
      difference := Rumoca.MathUtilities.fusedMultiplyAdd(-numerator,Cuda.divide(1,denominator),base);
    end bracket;
    package Search
      extends Rumoca.Benchmarks.MuJoCo.Warp.LineSearch(
        redeclare function divide = Cuda.divide,
        redeclare function squareRoot = Cuda.squareRoot,
        redeclare function subtractQuotient = WalkingNewton.bracket);
    end Search;
  end WalkingNewton;

  function activeRows
    input Real rows[64,28];
    output Integer count;
  algorithm
    count := 0;
    for i in 1:64 loop
      if rows[i,27] <= 0 then
        break;
      end if;
      count := count + 1;
    end for;
    assert(count >= 15, "Expected a leading dry-friction row for each motor");
  end activeRows;

  function scaleInertia
    input Real smooth[219];
    output Real scale;
  algorithm
    scale := Arithmetic.inertiaScale(smooth[1:156],Layout.diagonal);
  end scaleInertia;

  function momentum
    input Real smooth[219], vector[21];
    input Integer axis;
    output Real value;
  algorithm
    value := Arithmetic.massProductRow(smooth[1:156],Layout.warpRowOffset,Layout.warpGather,vector,axis);
  end momentum;

  function projectRow
    input Real row[28], vector[21];
    input Boolean subtractReference;
    output Real value;
  algorithm
    value := 0;
    for i in 1:21 loop
      value := fusedMultiplyAdd(row[i],vector[i],value);
    end for;
    if subtractReference then
      value := value - row[26];
    end if;
  end projectRow;

  function transposeRow
    input Real rows[64,28], force[64];
    input Integer count, axis;
    output Real value;
  algorithm
    value := 0;
    for row in 1:64 loop
      if row > count then
        break;
      end if;
      value := fusedMultiplyAdd(rows[row,axis],force[row],value);
    end for;
  end transposeRow;

  function applyDamping
    input Real inertiaAndRate[2], stepSize;
    output Real value;
  algorithm
    value := Integration.dampedDiagonal(inertiaAndRate[1],stepSize,inertiaAndRate[2]);
  end applyDamping;

  function searchTerms
    input Real solution, gradient;
    output Real values[3];
  algorithm
    values := {-solution,solution*solution,gradient*solution};
  end searchTerms;

  function integrateState
    input Real position[22], velocity[21], acceleration[21], stepSize;
    output Real next[43];
  algorithm
    next[23:43] := Integration.advanceVelocity(velocity,acceleration,stepSize);
    next[1:22] := Integration.advancePosition(position,next[23:43],Layout.jointType,
      Layout.positionStart,Layout.velocityStart,stepSize);
  end integrateState;

  input Real warm[21] = zeros(21), states[64] = zeros(64), prior[64] = zeros(64);
  input Real denseRow[28] = zeros(28), entry = 0, factor = 1, previousValue = 0;
  input Integer rowIndex = 1, columnIndex = 1, count = 15, oldState = 0, iteration = 0, limit = 10;
  input Boolean changed = true, active = true, frictionRow = true, equalityRow = false;
  input Real norm = 0, improvement = 0, gradient = 0, weight = 1, residual = 0, loss = 0;
  input Real massAcceleration = 0, smoothForce = 0, direction = 0, massDirection = 0;
  input Real sums[2] = zeros(2), gauss[2] = zeros(2), point[3] = zeros(3);
  input Real left[4] = zeros(4), right[4] = zeros(4), trial[3] = zeros(3), points[3,3] = zeros(3,3);
  input Real costAtZero = 0, scale = 1, decrement = 0, searchSquared = 0, inertiaScale = 1;
  input Real tolerance = 1e-6, lineTolerance = 0.01, alpha = 0;
  output Integer activeCount, newState, nextIteration;
  output Boolean quadraticChanged, stateChanged, finished, overflow;
  output Real diagonal, damped, inverse[1], scaled, eliminated, pivots[2], terms[3];
  output Real inertiaReciprocal, seed, ma, projectionValue, rowForce, transposeValue;
  output Real h, adjusted, grad, gradSquare, nextScale, nextNorm, nextDecrement, recovered, integrated[43];
  output Real linear[2], equality[2], rowPoint[4], quadratic[3], decision[7], trialAlpha[3], updated[11];
  output Real rowTrials[3,3], tileSum, advanced;
protected
  Clock tick = Clock(1,200);
equation
  when tick then
    activeCount = activeRows(sample(rows));
    inertiaReciprocal = scaleInertia(sample(smooth));
    diagonal = Hessian.inertiaEntry(sample(smooth),sample(rowIndex),sample(columnIndex));
    damped = applyDamping({sample(entry),sample(factor)},sample(stepSize));
    seed = Arithmetic.initialAccelerationElement(sample(entry),sample(previousValue),sample(count),sample(active),sample(changed));
    ma = momentum(sample(smooth),sample(warm),sample(rowIndex));
    projectionValue = projectRow(sample(denseRow),sample(warm),sample(active));
    (rowForce,newState,quadraticChanged,stateChanged) = Arithmetic.trackedConstraint(
      sample(residual),sample(weight),sample(loss),sample(equalityRow),sample(frictionRow),sample(oldState));
    transposeValue = transposeRow(sample(rows),sample(prior),sample(count),sample(columnIndex));
    h = Hessian.cell(sample(smooth),sample(rows),sample(states),sample(count),sample(rowIndex),sample(columnIndex));
    adjusted = Hessian.update(sample(entry),sample(rows),sample(states),sample(prior),
      sample(count),sample(rowIndex),sample(columnIndex));
    (grad,gradSquare) = Stages.gradientAndSquare(sample(smoothForce),sample(entry),sample(massAcceleration));
    (nextScale,nextNorm,nextDecrement) = Stages.update(sample(scale),sample(norm),sample(decrement),
      sample(alpha),sample(changed));
    pivots = Stages.factorPivot(sample(entry));
    inverse = Stages.inverseDiagonal(sample(entry));
    scaled = Stages.scaleEntry({sample(entry),sample(factor)});
    eliminated = Stages.eliminateEntry({sample(entry),sample(factor),sample(previousValue)});
    terms = searchTerms(sample(entry),sample(gradient));
    linear = Line.smoothQuadratic(sample(massAcceleration),sample(smoothForce),sample(direction),sample(massDirection),sample(sums));
    equality = Line.equalityQuadratic(sample(residual),sample(direction),sample(weight),sample(sums));
    rowPoint = WalkingNewton.Search.pyramidalPoint(sample(residual),sample(direction),sample(weight),sample(loss),
      sample(alpha),sample(frictionRow),sample(active));
    rowTrials = WalkingNewton.Search.pyramidalTrials(sample(residual),sample(direction),sample(weight),sample(loss),
      sample(trial),sample(frictionRow));
    quadratic = Line.smoothPoint(sample(gauss),sample(alpha));
    decision = Line.firstTrial(sample(gauss),sample(point),sample(costAtZero),sample(scale),sample(decrement),
      sample(searchSquared),sample(inertiaScale),sample(tolerance),sample(lineTolerance));
    trialAlpha = WalkingNewton.Search.nextTrials(sample(left),sample(right));
    updated = WalkingNewton.Search.advanceBracket(sample(left),sample(right),sample(trial),sample(points),
      sample(tolerance),sample(alpha),sample(improvement));
    advanced = sum(Line.advanceValue(sample(alpha),sample(direction),sample(residual)));
    tileSum = Line.addTileComponent(sample(alpha),sample(improvement));
    (nextIteration,finished,overflow) = Stages.stopping(sample(inertiaScale),sample(norm),sample(decrement),
      sample(improvement),sample(alpha),sample(tolerance),sample(iteration),sample(limit));
    recovered = Stages.recover(sample(massAcceleration),sample(smoothForce),sample(gradient),sample(scale),sample(active));
    integrated = integrateState(sample(configuration),sample(velocity),sample(warm),sample(stepSize));
  end when;
end MicroDuckWalkingContact;
