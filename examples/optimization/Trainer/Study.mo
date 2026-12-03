// SPDX-License-Identifier: Apache-2.0
within Trainer;
model Study "Run the parametric cruise study and write the four CFD fields"
  parameter String fileName="aircraft.csv";
  parameter Real speed=56.59,initialDesign[nDesign]=baseline;
  parameter Integer starts=1,iterations=8000,volumeSteps=8,levels=1;
  parameter Boolean useLattice=false;
  parameter Boolean saveHistory=false;
  final parameter Integer complete(fixed=false);
initial algorithm
  complete:=recordCase(fileName,starts,iterations,volumeSteps,levels,speed,initialDesign,useLattice,saveHistory);
  annotation(experiment(StopTime=0));
end Study;
