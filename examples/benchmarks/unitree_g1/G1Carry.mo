// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
model G1Carry "G1 and the free 2 kg cuboid from the contact-start task"
  import K = Rumoca.MultiBodyLie.FusedKinematics;
  import R = Rumoca.MultiBodyLie.RootFrame;
  import dot3 = Rumoca.LinearAlgebra.FusedProducts.dot3;
  import P = Rumoca.MultiBodyLie.PyramidBlocks;
  import H = Rumoca.MultiBodyLie.HingeSteps;
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;
  import Load = G1CarryData;
  import Gyro = Rumoca.MultiBodyLie.FreeBodyImplicit;
  import Loads = Rumoca.MultiBodyLie.HingeLoads;
  import Box = Rumoca.MultiBodyLie.BoxManifold;
  import Rig = HingeRig;
  extends G1Sensitivity(redeclare package Scene = G1CarryData);

  final parameter Integer sceneTable[536,3] = Box.appendBody(Rig.body,Rig.pair,Load.geomHalfLength);

  function boxPose "Geometry frame of the box relative to its free joint"
    input Real body[7];
    output Real geometry[12] "World pose, half extents, broad-phase radius and inverse weight";
  protected
    constant Real half[3] = Load.half;
  algorithm
    geometry[1:10] := Box.pose(body,cat(1,Load.center,Load.orientation,half));
    geometry[11] := sqrt(half*half);
    geometry[12] := 1/Load.payload;
  end boxPose;

  function loadSystem "The load has its own root, six tangent columns and no actuators"
    input Real start[16];
    output Real mass[6,6], rhs[6], rotation[3,3];
  protected
    Real axes[9], state[16], momentum[6], entry[1], columns[6,6];
  algorithm
    axes := baseAxes(start[4:7]);
    for i in 1:3 loop
      rotation[:,i] := axes[3*i-2:3*i];
    end for;
    columns := zeros(6,6);
    columns[1:3,4:6] := identity(3);
    columns[4:6,1:3] := transpose(rotation);
    state := H.spatial(start[1:7],start[1:3],start[8:16],Scene.freeBodies[1,:]);
    rhs := baseRhs(start[4:7],state[1:6]);
    mass := zeros(6,6);
    for i in 1:6 loop
      momentum := H.momentum(state[7:16],columns[i,:]);
      for j in 1:6 loop
        if j > i then
          break;
        end if;
        entry := H.mass(columns[j,:],momentum);
        mass[i,j] := entry[1];
        mass[j,i] := mass[i,j];
      end for;
    end for;
  end loadSystem;

  function sceneMaterial "A zero source row denotes an added box pair"
    input Integer source;
    input Boolean floorPair;
    input Real friction;
    output Real material[2];
  algorithm
    if source > 0 then
      material := contactData(source,friction);
    else
      material := {3.0,if floorPair then 0.6 else 1.0};
    end if;
  end sceneMaterial;

  function coupledContacts "All forces enter through the free-body contact Jacobian"
    input Real position[30,3], orientation[30,4], rotation[3,3], axis[29,3];
    input Real start[16], loadRotation[3,3], hinge[29], v[41], fric;
    output Real J[93,3,24];
    output Integer column[93,24], edges[93];
    output Real mu[93], weight[320], reference[320];
    output Integer contacts, rows, limits;
  protected
    Real shapes[33,9], origins[31,3], geometry[12], shape[11], point[64,3], basis[64,3,3], gap[64], material[2], friction[64];
    Integer owner, ids[64], pairs[64,2], dimension[64], table[536,3];
  algorithm
    table := Box.appendBody(Rig.body,Rig.pair,Load.geomHalfLength);
    for i in 1:33 loop
      owner := Rig.body[i];
      shape := geomData(i);
      shapes[i,:] := H.geomPose(cat(1,position[owner,:],orientation[owner,:]),shape[2:10]);
    end for;
    geometry := boxPose(start[1:7]);
    (contacts,ids,pairs,point,basis,gap) := Box.collect(64,Rig.body,table,shapes,
      geometry[1:10],geometry[11],31,true);
    dimension := fill(1,64);
    friction := zeros(64);
    for i in 1:64 loop
      if i > contacts then
        break;
      end if;
      material := sceneMaterial(table[ids[i],3],table[ids[i],1] == 0,fric);
      dimension[i] := integer(material[1]);
      friction[i] := material[2];
    end for;
    origins[1:30,:] := position;
    origins[31,:] := start[1:3];
    (J,column,edges,mu,weight,reference,rows,limits) := P.assemble(320,Rig.parent,
      origins,cat(1,rotation,loadRotation),axis,
      cat(1,Scene.bodyInvWeight,{geometry[12]}),Scene.hingeInvWeight,hinge,Rig.jointRange,
      v,contacts,pairs,dimension,point,basis,friction,gap,Rig.solref,Rig.solimp,Rig.stepSize,24);
  end coupledContacts;

  function assembleScene "Two independent inertia blocks coupled only by constraint rows"
    input Real q[43], v[41], target[29], friction, offset[3];
    output Real mass[41,41], rhs[41], smooth[41], J[93,3,24];
    output Integer column[93,24], edges[93];
    output Real mu[93], weight[320], reference[320];
    output Integer contacts, rows, limits;
  protected
    Real position[30,3], orientation[30,4], rotation[30,3,3], axis[29,3];
    Real center[30,3], inertia[35,35], bias[35], drive[6], loadStart[16], loadMass[6,6], force[6], loadRotation[3,3];
  algorithm
    (position,orientation,axis,rotation) := K.poses(Rig.parent,Rig.offset,Rig.mountOrientation,
      Rig.axis,q[1:36],DeviceRounding.inverseNorm(q[4:7]));
    center := Rig.center;
    center[16,:] := center[16,:]+offset;
    (inertia,bias) := R.massAndBias(Rig.parent,position,orientation,rotation,axis,
      Rig.bodyMass,center,Rig.principal,Rig.inertiaOrientation,Scene.armature,v[1:35],Rig.gravity);
    loadStart := initialize(q[37:43],v[36:41]);
    (loadMass,force,loadRotation) := loadSystem(loadStart);
    mass := zeros(41,41);
    mass[1:35,1:35] := inertia;
    mass[36:41,36:41] := loadMass;
    rhs := cat(1,-bias,force);
    for i in 1:29 loop
      drive := jointData(i,{q[7+i],v[6+i],target[i]});
      rhs[i+6] := drive[1]-bias[i+6];
    end for;
    smooth := DeviceRounding.solve(mass,rhs);
    (J,column,edges,mu,weight,reference,contacts,rows,limits) := coupledContacts(position,
      orientation,rotation[1,:,:],axis,loadStart,loadRotation,q[8:36],v,friction);
  end assembleScene;

  function loadRotation "Normalized frame of the independent free body"
    input Real orientation[4];
    output Real rotation[3,3];
  protected
    Real axes[9];
  algorithm
    axes := baseAxes(orientation*DeviceRounding.inverseNorm(orientation));
    for j in 1:3 loop
      rotation[:,j] := axes[3*j-2:3*j];
    end for;
  end loadRotation;

  function loadCovector "Correction before the symmetric implicit adjoint solve"
    input Real orientation[4], lower[21], state[9] "Angular velocity and implicit seed";
    output Real rhs[6];
  protected
    Real columns[6,3];
  algorithm
    columns := Gyro.velocityColumns(loadRotation(orientation),state[1:3],Load.payload,Load.center,Load.centralInertia);
    rhs := Gyro.reducedCovector(columns,lower,state[4:9],Load.payload,Rig.stepSize);
  end loadCovector;

  function loadRoot "Compose contact, inertial and implicit gyroscopic loads in tangent space"
    input Real state[34], forces[34], orientation[4], omega[3], angular[6], y[6], rate[6];
    output Real gradient[13];
  protected
    Real rotation[3,3], linear[3], load[6], advanced[3];
  algorithm
    rotation := loadRotation(orientation);
    for k in 1:3 loop
      linear[k] := dot3(rotation[:,k],y[1:3]);
    end for;
    advanced := angular[1:3]-(angular[1:3]-angular[4:6]);
    load := Gyro.gyroLoad(omega,Load.payload,Load.center,Load.centralInertia,Rig.stepSize,
      cat(1,advanced,linear,y[4:6]),Loads.rootMoment(state,forces),
      rate[4:6]+R.inverseRotate(state[4:7],forces[8:10]));
    gradient := cat(1,forces[1:3],2*K.product(orientation,cat(1,{0.0},load[1:3])),
      rate[1:3],load[4:6]);
  end loadRoot;

  function loadRate "Implicit gyroscopic update of the unconstrained free joint"
    input Real orientation[4], omega[3], lower[21], momentum[6];
    output Real result[6];
  protected
    Real A[6,6];
    Boolean accepted;
  algorithm
    A := Gyro.systemMatrix(loadRotation(orientation),omega,lower,
      Load.payload,Load.center,Load.centralInertia,Rig.stepSize);
    (result,accepted) := Rumoca.LinearAlgebra.solveVector(A,momentum);
    assert(accepted, "Singular free-body implicit dynamics");
  end loadRate;

  function advanceScene "Solve for all 41 rates and integrate each quaternion in its local frame"
    input Real q[43], v[41], warm[41];
    input Real mass[41,41], rhs[41], smooth[41], J[:,3,24];
    input Integer column[size(J,1),24], edges[size(J,1)];
    input Real mu[size(J,1)], weight[:], reference[size(weight,1)];
    input Integer contacts, rows, limits;
    output Real result[129];
  protected
    Real position[36], loadPosition[7], velocity[41], acceleration[41], rate[41], advanced[41];
    Real damped[41,41], config[7], lower[21];
    Integer iterations;
  algorithm
    (acceleration,rate,iterations) := DeviceRounding.newton(mass,rhs,warm,J,column,edges,
      mu,weight,reference,rows,Scene.meanInertia,Scene.iterations,1e-8,limits,smooth);
    damped := mass;
    for i in 1:29 loop
      config := implicitParameters(i,mass[i+6,i+6]);
      damped[i+6,i+6] := config[1];
    end for;
    advanced := DeviceRounding.solve(damped,rate);
    lower := zeros(21);
    for i in 1:6 loop
      for j in 1:6 loop
        if j <= i then
          lower[div(i*(i-1),2)+j] := damped[35+i,35+j];
        end if;
      end for;
    end for;
    advanced[36:41] := loadRate(q[40:43],v[39:41],lower,rate[36:41]);
    velocity := {fma(Rig.stepSize,advanced[i],v[i]) for i in 1:41};
    position := DeviceRounding.integrate(q[1:36],velocity[1:35],Rig.stepSize);
    loadPosition := DeviceRounding.integrate(q[37:43],velocity[36:41],Rig.stepSize);
    result := cat(1,position,loadPosition,velocity,acceleration,
      {1.0*iterations,1.0*contacts,1.0*rows,1.0*limits});
  end advanceScene;

  function sceneStep
    input Real q[43], v[41], warm[41], target[29], friction, offset[3];
    output Real result[129];
  protected
    Real mass[41,41], rhs[41], smooth[41], J[93,3,24];
    Integer column[93,24], edges[93];
    Real mu[93], weight[320], reference[320];
    Integer contacts, rows, limits;
  algorithm
    (mass,rhs,smooth,J,column,edges,mu,weight,reference,contacts,rows,limits) :=
      assembleScene(q,v,target,friction,offset);
    result := advanceScene(q,v,warm,mass,rhs,smooth,J,column,edges,mu,weight,reference,
      contacts,rows,limits);
  end sceneStep;

  input Real qScene[43] = cat(1,Rig.home,{1.0,0.0,0.2,1.0,0.0,0.0,0.0});
  input Real vScene[41] = zeros(41), wScene[41] = zeros(41);
  input Real lowerSample[21] = ones(21);
  output Real stateScene[129], materialResult[2], loadRateResult[6];
  output Real boxPoseResult[12], loadCovectorResult[6], loadRootResult[13], cornerLoads[6];
  output Real cornerResult[13];
  output Real boxResult[28], frameResult[15], surfacesResult[14];
  output Real poseResult[23], surfaceSeedResult[7], surfaceWorkResult[1];
equation
  when tick then
    stateScene = sceneStep(sample(qScene),sample(vScene),sample(wScene),sample(u),sample(friction),sample(torsoOffset));
    loadRateResult = loadRate(sample(qScene[40:43]),sample(vScene[39:41]),sample(lowerSample),sample(wScene[36:41]));
    loadCovectorResult = loadCovector(sample(qScene[40:43]),sample(lowerSample),sample(wScene[33:41]));
    loadRootResult = loadRoot(sample(bodyState),sample(vScene[1:34]),sample(qScene[40:43]),
      sample(vScene[39:41]),sample(wScene[36:41]),sample(wScene[1:6]),sample(wScene[7:12]));
    cornerLoads = Box.cornerLoad(sample(sampleValues[1:10]),sample(index),sample(wScene[1:13]));
    frameResult = Box.placement(sample(qScene[1:10]));
    surfacesResult = Box.capsuleSurfaces(sample(vScene[1:8]),sample(qScene[1:15]));
    poseResult = Box.poseDirection(sample(vScene[1:8]),sample(qScene[1:15]),sample(index));
    surfaceSeedResult = Box.surfaceSeed(sample(qScene[1:13]),sample(vScene[1:13]));
    surfaceWorkResult = Box.surfaceWork(sample(qScene[1:7]),sample(vScene[1:7]));
    materialResult = sceneMaterial(sample(index),sample(plane),sample(friction));
    boxPoseResult = boxPose(sample(sampleValues[1:7]));
    cornerResult = Box.floorWitness(sample(sampleValues[1:10]),sample(index));
    boxResult = Box.capsulePoints(sample(sampleValues[1:8]),sample(sampleValues[9:18]));
  end when;
end G1Carry;
