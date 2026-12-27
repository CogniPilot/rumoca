// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
model ChainGrid "Strided launches of the generated arithmetic probe"
  input Real groups;
  input Real points;
  input Real depth;
  input Real lanes;
  input Real threads;
  input Real registers;
  input Real sharedBytes;
  input Real residentLimit;
  input Real clockGHz;
  input Real dispatchNs;
  // Instruction counts from the generated loop, supplied by the target.
  parameter Real loopFp=2, loopInt=8, loopOther=3;
  parameter Real visitInt=11, visitOther=8;
  parameter Real setupInt=28, setupOther=11;
  parameter Real chainCycles=24, loadCycles=220;
  parameter Real bandwidthFraction=0.65;
  output Real shape[12] "Dimensionless, fixed scales independent of the sample set";
  output Real issueNs;
  output Real memoryNs;
  output Real dependencyNs;
  output Real estimatedNs;
  output Real resident;
protected
  replaceable model Deployment
    extends Rumoca.Compute.Execution.WarpGrid(
      redeclare model Device = Rumoca.Compute.Hardware.Rtx3090);
  end Deployment;
  Deployment grid;
  Real words;
  Real sectors;
  Real workingSet;
  Real loops;
  Real setupWeight;
  Real fill;
  Real activeWarps;
equation
  grid.groups = groups;
  grid.points = points;
  grid.lanes = lanes;
  grid.groupsPerBlock = threads/max(1,lanes);
  grid.registers = registers;
  grid.sharedBytes = sharedBytes;
  grid.residentLimit = residentLimit;
  grid.clockGHz = clockGHz;
  grid.dispatchNs = dispatchNs;
  grid.barriers = 0;
  grid.barrierCycles = 0;

  // The bounded Modelica loop tests its break condition before computing
  // the next element. There is no extra check at its upper bound.
  loops = min(depth+1,128);
  setupWeight = 1/max(1,grid.passes);
  grid.fp32 = loops*loopFp;
  grid.int32 = loops*loopInt+visitInt+setupWeight*setupInt;
  grid.other = loops*loopOther+visitOther+setupWeight*setupOther;
  grid.fp64 = 0;
  grid.dependencyCycles = loadCycles+loops*chainCycles;

  // Contiguous, aligned input and output. For small teams a warp can
  // request a different sector per team. Repeatedly visiting the same
  // sector need not cause repeated DRAM transactions.
  words = grid.gpu.sectorBytes/4;
  sectors = min(points,max(points/words,grid.passes));
  workingSet = 8*points*groups;
  grid.globalSectors = 2*sectors;
  grid.missFraction = min(1,workingSet/max(1,grid.gpu.cacheBytes))*
    points/max(1,sectors*words);
  grid.sustainedFraction = bandwidthFraction;
  resident = grid.resident;
  issueNs = grid.issueNs;
  memoryNs = grid.memoryNs;
  dependencyNs = grid.dependencyNs;
  estimatedNs = grid.estimatedNs;

  fill = grid.blocks/max(1,grid.waves*grid.gpu.multiprocessors*resident);
  activeWarps = min(resident,grid.blocks/grid.gpu.multiprocessors)*grid.warpsPerBlock;
  shape[1] = log(max(1,groups))/4-1;
  shape[2] = log(max(1,points))/3-1;
  shape[3] = log(max(1,depth))/2.5-1;
  shape[4] = log(max(1,lanes))/3-1;
  shape[5] = log(max(1,threads)/128);
  shape[6] = log(max(1,grid.passes))/3;
  shape[7] = 1-grid.utilization;
  shape[8] = resident*grid.warpsPerBlock/grid.gpu.warpsPerSm;
  shape[9] = log(1+activeWarps/grid.gpu.schedulersPerSm)/2;
  shape[10] = log(max(1,grid.waves))/3;
  shape[11] = fill;
  shape[12] = log(max(1,sectors*words/max(1,points)))/2;
end ChainGrid;
