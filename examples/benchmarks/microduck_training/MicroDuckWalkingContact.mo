// SPDX-License-Identifier: Apache-2.0
// Flat walking specialization of MuJoCo Warp 4.1.0 rigid body dynamics,
// plane-convex contact, constraint assembly and Newton line search.
// smooth.py, collision_primitive.py, constraint.py and solver.py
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
  import Geometry = Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry;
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

  function subtreeCenter "One ordered moment per dynamic subtree, as in Warp smooth.py"
    input Real centers[17,3], mass[17], subtreeMass;
    input Integer body;
    output Real center[3];
  protected
    Real moment[3];
  algorithm
    moment := zeros(3);
    for offset in 0:15 loop
      if offset >= Layout.subtreeSize[body] then
        break;
      end if;
      for i in 1:3 loop
        moment[i] := fusedMultiplyAdd(centers[body+offset,i],mass[body+offset],moment[i]);
      end for;
    end for;
    center := Geometry.centerFromMoment(moment,subtreeMass,centers[body,:]);
  end subtreeCenter;

  function floorCenter "The floor's only child subtree is the floating base"
    input Real origin[3], floorMass, baseCenter[3], baseMass, totalMass;
    output Real center[3];
  protected
    Real moment[3];
  algorithm
    for i in 1:3 loop
      moment[i] := fusedMultiplyAdd(baseCenter[i],baseMass,origin[i]*floorMass);
    end for;
    center := Geometry.centerFromMoment(moment,totalMass,origin);
  end floorCenter;

  function freeAxes
    input Real orientation[4], center[3], anchor[3];
    output Real axes[6,6];
  algorithm
    axes := zeros(6,6);
    for i in 1:3 loop
      axes[i,i+3] := 1;
    end for;
    axes[4:6,:] := Geometry.rotationalAxes(orientation,center-anchor);
  end freeAxes;

  function hingeAxis
    input Real axis[3], center[3], anchor[3];
    output Real motion[6];
  algorithm
    motion := Geometry.angularAxis(axis,center-anchor);
  end hingeAxis;

  function baseMotion "Differentiate all rotation axes before applying their velocities"
    input Real axes[6,6], rates[6], gravity[3];
    output Real motion[2,6];
  protected
    Real linear[6];
  algorithm
    motion := zeros(2,6);
    motion[2,4:6] := -gravity;
    for i in 1:3 loop
      motion[1,:] := Rigid.addVelocity(motion[1,:],axes[i,:],rates[i]);
      motion[2,:] := Rigid.addVelocity(motion[2,:],zeros(6),rates[i]);
    end for;
    linear := motion[1,:];
    for i in 4:6 loop
      motion[2,:] := Rigid.addVelocity(motion[2,:],Rigid.motionCross(linear,axes[i,:]),rates[i]);
      motion[1,:] := Rigid.addVelocity(motion[1,:],axes[i,:],rates[i]);
    end for;
  end baseMotion;

  function walkingWrench "Follow the base and the ordered hinge prefix of one body"
    input Real base[2,6], axes[21,6], rates[21], inertia[10];
    input Integer body;
    output Real wrench[6];
  protected
    Real velocity[6], acceleration[6];
    Integer first, last, axis;
  algorithm
    velocity := base[1,:];
    acceleration := base[2,:];
    if body > 2 then
      last := Layout.bodyFirstAxis[body];
      first := Layout.massColumn[Layout.packedStart[last]+6];
      for offset in 0:4 loop
        axis := first + offset;
        if axis > last then
          break;
        end if;
        acceleration := Rigid.addVelocity(acceleration,Rigid.motionCross(velocity,axes[axis,:]),rates[axis]);
        velocity := Rigid.addVelocity(velocity,axes[axis,:],rates[axis]);
      end for;
    end if;
    wrench := Rigid.bodyWrench(inertia,velocity,acceleration,zeros(6),false);
  end walkingWrench;

  function axisForce "Project the ordered subtree wrench and apply the motor limits"
    input Real wrenches[17,6], motion[6], velocity, damping, applied;
    input Real control, controlRange[2], forceRange[2];
    input Integer axis;
    output Real values[3];
  protected
    Real composite[6], passive[1], result[1], clipped;
    Integer body;
  algorithm
    body := Layout.axisBody[axis];
    composite := wrenches[body,:];
    for offset in 1:15 loop
      if offset >= Layout.subtreeSize[body] then
        break;
      end if;
      composite := composite + wrenches[body+offset,:];
    end for;
    values[1] := Rigid.spatialDot(motion,composite);
    values[2] := 0;
    if axis > 6 then
      clipped := max(controlRange[1],min(controlRange[2],control));
      values[2] := max(forceRange[1],min(forceRange[2],clipped));
    end if;
    passive := Rigid.linearDamping({velocity},{damping});
    result := Rigid.smoothForce(passive,{values[1]},{values[2]},{applied});
    values[3] := result[1];
  end axisForce;

  function massSpan
    input Integer axis;
    output Integer span[2];
  algorithm
    span := {Layout.packedStart[axis],Layout.diagonal[axis]};
  end massSpan;

  function massRow "The longest row contains six base axes and five hinges"
    input Real inertia[17,10], axes[21,6], armature;
    input Integer axis;
    output Real values[11];
  protected
    Real composite[10], momentum[6];
    Integer body, first, count;
  algorithm
    body := Layout.axisBody[axis];
    composite := inertia[body,:];
    for offset in 1:15 loop
      if offset >= Layout.subtreeSize[body] then
        break;
      end if;
      composite := composite + inertia[body+offset,:];
    end for;
    momentum := Rigid.inertiaProduct(composite,axes[axis,:],true);
    first := Layout.packedStart[axis];
    count := Layout.diagonal[axis] - first + 1;
    values := zeros(11);
    for i in 1:10 loop
      if i >= count then
        break;
      end if;
      values[i] := Rigid.spatialDot(axes[Layout.massColumn[first+i-1],:],momentum);
    end for;
    values[count] := armature + Rigid.spatialDot(axes[axis,:],momentum);
  end massRow;

  function jointRow "Jacobian entry and four tail values for friction or a joint stop"
    input Real position, velocity, dry, dofWeight, reference[2], impedance[5];
    input Real bounds[2], safety, stepSize;
    input Integer side "Zero for dry friction, one or two for lower or upper stop";
    output Real row[5] "An inactive stop has a zero Jacobian";
  protected
    Real distance, signJ, parameters[3];
  algorithm
    row := zeros(5);
    assert(side <> 0 or dry > 0, "Walking profile requires friction on every hinge");
    signJ := if side == 2 then -1 else 1;
    distance := if side == 0 then 0 else signJ*(position-bounds[max(1,side)])-safety;
    if side == 0 or distance < 0 then
      parameters := Rows.stiffnessDampingImpedance(reference,impedance,distance,stepSize,true);
      row[1] := signJ;
      row[2] := signJ*velocity;
      row[3] := if side == 0 then 0 - parameters[2]*velocity
        else fusedMultiplyAdd(-parameters[1]*parameters[3],distance,-parameters[2]*row[2]);
      row[4] := 1/max(dofWeight*(1-parameters[3])/parameters[3],1e-15);
      row[5] := if side == 0 then dry else 0;
    end if;
  end jointRow;

  function contactActive
    input Real contact[14];
    output Boolean eligible;
  algorithm
    eligible := contact[5] >= 0 and contact[1] < 0;
  end contactActive;

  function contactAxis "One column for all four pyramidal edges of a sole contact"
    input Real state[21,26], contact[14], material[14], velocity[21];
    input Integer foot, column;
    output Real edge[8] "Four Jacobian entries followed by their rounded velocity products";
  protected
    Integer body;
    Real motion[3], speed, normal, tangent1, tangent2;
  algorithm
    body := if foot == 1 then 7 else 17;
    motion := zeros(3);
    speed := 0;
    // The inert floor contributes no motion. Padding still goes through projection
    // and the cone arithmetic to preserve each signed zero.
    if column <= 21 then
      speed := velocity[column];
      if Layout.bodyAffects[body,column] then
        motion := state[column,4:6] + Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry.crossProduct(
          state[column,1:3],contact[2:4]-state[Layout.bodyRoot[body],14:16]);
      end if;
    end if;
    normal := projection(motion,contact[6:8]);
    tangent1 := projection(motion,contact[9:11]);
    tangent2 := projection(motion,contact[12:14]);
    edge[1] := fusedMultiplyAdd(tangent1,material[2],normal);
    edge[2] := fusedMultiplyAdd(tangent1,-material[2],normal);
    edge[3] := fusedMultiplyAdd(tangent2,material[3],normal);
    edge[4] := fusedMultiplyAdd(tangent2,-material[3],normal);
    edge[5:8] := edge[1:4]*speed;
  end contactAxis;

  function contactTail "Finish a pyramidal row after the ordered velocity reduction"
    input Real contact[14], material[14], bodyWeight[17,2], inverseSqrtRatio, stepSize, speed;
    input Integer foot;
    output Real tail[4];
  protected
    Integer body;
    Real parameters[3], weight;
  algorithm
    body := if foot == 1 then 7 else 17;
    weight := Rows.pyramidalInverseWeight(bodyWeight[1,1]+bodyWeight[body,1],material[2],
      inverseSqrtRatio);
    parameters := Rows.stiffnessDampingImpedance(material[7:8],material[9:13],contact[1],stepSize,true);
    tail[1] := speed;
    tail[2] := fusedMultiplyAdd(-parameters[1]*parameters[3],contact[1],-parameters[2]*speed);
    tail[3] := 1/max(weight*(1-parameters[3])/parameters[3],1e-15);
    tail[4] := 0;
  end contactTail;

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
  input Real centers[17,3] = zeros(17,3), masses[17] = ones(17), mass = 1, subtreeMass = 1;
  input Real rootCenter[3] = zeros(3), principal[3] = ones(3), bodyInertia[10] = zeros(10);
  input Integer bodyIndex = 2, axisIndex = 1;
  output Real center[3] = subtreeCenter(centers,masses,subtreeMass,bodyIndex);
  output Real floorMoment[3] = floorCenter(position,mass,rootCenter,mass,subtreeMass);
  output Real shiftedInertia[10] = Geometry.bodyInertia(position,orientation,mass,principal,rootCenter);
  output Real baseAxes[6,6] = freeAxes(bodyOrientation,rootCenter,localAnchor);
  output Real hinge[6] = hingeAxis(localAxis,rootCenter,localAnchor);
  input Real spatial[21,26] = zeros(21,26), smooth[219] = zeros(219);
  input Real velocity[21] = zeros(21), armature = 0, damping = 0, speed = 0;
  input Real gravity[3] = {0,0,-9.81}, control = 0, applied = 0;
  input Real controlRange[2] = zeros(2), forceRange[2] = zeros(2);
  input Real axes[21,6] = zeros(21,6), rates[6] = zeros(6), motion[6] = zeros(6);
  input Real inertia[17,10] = zeros(17,10), wrenches[17,6] = zeros(17,6);
  output Real base[2,6] = baseMotion(baseAxes,rates,gravity);
  output Real wrench[6] = walkingWrench(base,axes,velocity,bodyInertia,bodyIndex);
  output Real forceComponents[3] = axisForce(wrenches,motion,speed,damping,applied,control,controlRange,forceRange,axisIndex);
  output Integer packedSpan[2] = massSpan(axisIndex);
  output Real packedRow[11] = massRow(inertia,axes,armature,axisIndex);
  input Real configuration[22] = zeros(22), rows[64,28] = ones(64,28);
  input Real samplePoint[14] = zeros(14), bodyWeight[17,2] = ones(17,2);
  input Real hingePosition = 0, hingeSpeed = 0, dry = 1, dofWeight = 1;
  input Real rowRef[2] = ones(2), rowImp[5] = ones(5), bounds[2] = zeros(2), safety = 0;
  input Real inverseSqrtRatio = 1, stepSize = 0.005, edgeSpeed = 0;
  input Integer side = 0, foot = 1, column = 1;
  output Real hingeRow[5] = jointRow(hingePosition,hingeSpeed,dry,dofWeight,rowRef,rowImp,
    bounds,safety,stepSize,side);
  output Boolean penetrating = contactActive(samplePoint);
  output Real edges[8] = contactAxis(spatial,samplePoint,material,velocity,foot,column);
  output Real edgeTail[4] = contactTail(samplePoint,material,bodyWeight,inverseSqrtRatio,
    stepSize,edgeSpeed,foot);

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
  protected
    Integer point, pastLast;
  algorithm
    // Read the original one-based tables directly in massProductRow order.
    // Packing the complete gather into arguments here builds it in every lane.
    value := 0;
    point := Layout.rowStart[axis];
    pastLast := Layout.rowStart[axis+1];
    while point < pastLast loop
      value := fusedMultiplyAdd(smooth[Layout.massEntry[point]],vector[Layout.columns[point]],value);
      point := point + 1;
    end while;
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
