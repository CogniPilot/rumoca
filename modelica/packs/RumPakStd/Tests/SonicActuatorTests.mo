// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Tests;
model SonicActuatorTests "Check the nominal ankle model and reset behavior of the shared command lag"
  import A = RumPakStd.Entities.AgibotA3Ultra.SonicActuators;
  import T = RumPakStd.Entities.AgibotA3Ultra.AnkleJacobianTables;
  Real pose(start=-0.12,fixed=true);
  Real leftArmature[2], leftFeedforward[2];
  Real rightArmature[2], rightFeedforward[2];
  Real history[2,1], delayed[1], resetHistory[2,1], resetCommand[1];
equation
  der(pose)=0;
  (leftArmature,leftFeedforward)=A.nominalAnkle(T.jacobian[1,:,:,:,:],
    {pose,0.05},{1.5,-0.6},{2,-3},{0.9,1.2});
  (rightArmature,rightFeedforward)=A.nominalAnkle(T.jacobian[2,:,:,:,:],
    {0.10,-0.025},{-1.2,1.3},{-1,2},{1.3,0.8});
  assert(max(abs(leftArmature-{0.03393481781,0.01051499831}))<1e-8
    and max(abs(rightArmature-{0.03387625113,0.01052451259}))<1e-8,
    "Nominal rotor inertia must use the zero-pose Jacobian and per-motor scales");
  assert(max(abs(leftFeedforward-{0.00070883053,-0.00307632476}))<1e-8
    and max(abs(rightFeedforward-{-0.01884846893,0.01418290998}))<1e-8,
    "Feedforward must use the current velocity bias and the previous acceleration");
  (history,delayed)=Rumoca.Actuators.sampleDelay({{2},{1}},{3},2,false);
  (resetHistory,resetCommand)=Rumoca.Actuators.sampleDelay(history,{4},2,true);
  assert(delayed[1]==1 and history[1,1]==3 and history[2,1]==2,
    "Two samples of lag select the older command and advance the history");
  assert(resetCommand[1]==4 and min(resetHistory)==4 and max(resetHistory)==4,
    "Reset must fill command history with the first new command");
  annotation(experiment(StopTime=0.01,Interval=0.01));
end SonicActuatorTests;
