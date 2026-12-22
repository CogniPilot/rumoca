within RumPakStd.Worlds.Outdoor.Ocean.Harbor;
model TwinSterndrive "Twin propeller drives with local harbor wave elevation at each disk"
  parameter Real diameter=.40,halfSpacing=.58,transomX=-3.74,shaftZ=-.84;
  parameter Real shaftPower=224000 "Rated shaft power per drive [W]";
  input Real rpm,helm,surge,focus[3],yaw,rotation[3,3],tile[32,32],tide,swell[4];
  input Real localWave[2]=zeros(2) "Additional local surface elevations at the stern [m]";
  input Real differentialRPM=0,toe=0;
  output Real angles[2]=drive.angles;
  output Real steering=drive.steering,wetFraction=drive.wetFraction,thrust=drive.thrust;
  output Real force[3]=drive.force,moment[3]=drive.moment,centres[2,3]=drive.centres;
  output Real loads[2,6]=drive.loads,diskInduction=drive.diskInduction;
protected
  Real worldArm[2,3],depth[2];
  Rumoca.Marine.Propulsion.TwinSterndrive drive(
    diameter=diameter,halfSpacing=halfSpacing,transomX=transomX,shaftZ=shaftZ,shaftPower=shaftPower,
    rpm=rpm,differentialRPM=differentialRPM,toe=toe,helm=helm,surge=surge,upInBody=rotation[3,:],depth=depth);
equation
  for i in 1:2 loop
    worldArm[i,:]=[cos(yaw),-sin(yaw),0;sin(yaw),cos(yaw),0;0,0,1]*rotation*centres[i,:];
    depth[i]=tide+localWave[i]+Rumoca.Marine.Wreck.Perception.seaHeight(tile,focus[1]+worldArm[i,1],focus[2]+worldArm[i,2])
      +swell[1]*sin(swell[2]+(focus[1]+worldArm[i,1])*swell[3]+(focus[2]+worldArm[i,2])*swell[4])-focus[3]-worldArm[i,3];
  end for;
end TwinSterndrive;
