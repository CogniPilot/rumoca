within RumPakCities.Worlds.Survey;
model DroneFlight "Start in controlled hover above the survey"
  extends RumPakStd.Entities.Rdd2.InteractiveFlight(
    redeclare model Environment = World,
    world(sceneryPageSize=64),
    final waterPresent=TerrainData.waterCount>0,
    final freeSurface=World.freeSurface(system.sites[1,:],time,world.data),
    final waterGap=World.waterClearance(system.probeBottom),
    final airborneStart=true);
  output Real sceneryRadius(unit="m")=1.4 "Enclose rotor tips, sampled motion and page refresh distance";
end DroneFlight;
