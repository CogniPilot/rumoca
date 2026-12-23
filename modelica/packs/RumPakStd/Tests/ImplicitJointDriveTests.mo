// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Tests;
model ImplicitJointDriveTests "Check the 5 ms update against the bounded motor law"
  import Dynamics = RumPakStd.Entities.AgibotA3Ultra.ContactDynamics;
  import Surface = Rumoca.Simulation.Robotics.SurfaceContactQuery;
  import Tree = Rumoca.MultiBodyLie.TreeInertia;
  constant Real step=0.005;
  constant Real gain=100;
  constant Real damping=2;
  constant Real limit=1;
  constant Real commands[3]={0.01,1,-1};
  final parameter Integer columns[7]=1:7;
  final parameter Real mass[7]={1,1,1,1,1,1,2};
  final parameter Real normalRow[1,7]=[0,0,1,0,0,0,-0.2];
  final parameter Real driveRow[1,7]=[0,0,0,0,0,0,1];
  Real position(start=0,fixed=true);
  Real acceleration[3,7];
  Real nextSpeed[3];
  Real torque[3];
  Real coupledAcceleration[7], boundedAcceleration[7], boundedForce[2];
  Boolean coupledAccepted, boundedAccepted;
equation
  der(position)=0;
  for i in 1:3 loop
    acceleration[i,:]=Dynamics.acceleration(mass,zeros(7),1:8,columns,columns,
      columns,ones(7),{0,1},{1,7},{6,1},{0,1},zeros(2,3),{identity(3),identity(3)},
      {{0,0,1}},cat(1,zeros(6),{0.02}),zeros(1,3),{{0,0,1}},{1},{2},{0},0,0,0,
      {position},{{-2,2}},step,{limit},{commands[i]},{gain},{damping},applied=zeros(7),
      queryScene=function Surface.useExternalInputs(),enableGeometryContact=false,
      solveFree=function Tree.solveChecked());
    nextSpeed[i]=0.02+step*acceleration[i,7];
    torque[i]=gain*(commands[i]-position-step*nextSpeed[i])-damping*nextSpeed[i];
    assert(abs(2*acceleration[i,7]-min(limit,max(-limit,torque[i])))<1e-9,
      "The motor torque at the new position and speed must match the solved acceleration");
  end for;
  assert(abs(acceleration[2,7]-0.5)<1e-9 and abs(acceleration[3,7]+0.5)<1e-9,
    "The positive and negative motor torque bounds remain active at 5 ms");
  (coupledAcceleration,coupledAccepted)=Dynamics.quadraticDrives(
    mass,zeros(7),1:8,columns,columns,normalRow,{0.01},{1},1,{2},{0.01},{0.1});
  (boundedAcceleration,boundedForce,boundedAccepted)=Rumoca.Collision.UnilateralSolver.solve(
    diagonal(mass),cat(1,normalRow,driveRow),{0.01,100},{1,10},zeros(7),
    frictionLimit={0,2},scaledTolerance=1e-13);
  assert(coupledAccepted and boundedAccepted and max(abs(coupledAcceleration-boundedAcceleration))<1e-9,
    "The unsaturated drive reduction must agree with the bounded contact solve");
  annotation(experiment(StopTime=0.01,Interval=0.01));
end ImplicitJointDriveTests;
