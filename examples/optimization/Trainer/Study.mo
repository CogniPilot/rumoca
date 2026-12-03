// SPDX-License-Identifier: Apache-2.0
within Trainer;
model Study "Run the parametric cruise study and write the four CFD fields"
  parameter String fileName="aircraft.csv";
  parameter Real speed=56.59,initialDesign[nDesign]=baseline;
  parameter Integer starts=1,iterations=80000,volumeSteps=8,levels=1;
  parameter Integer refinementBudget(min=0)=40 "Maximum VLM trust-region trials";
  parameter Boolean useLattice=false;
  parameter Boolean saveHistory=false;
  final parameter Integer complete(fixed=false);
initial algorithm
  complete:=recordCase(fileName,starts,iterations,volumeSteps,levels,speed,initialDesign,useLattice,saveHistory,refinementBudget);
  annotation(experiment(StopTime=0));
end Study;
