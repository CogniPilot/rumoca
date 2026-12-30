within RumPakStd.Entities.Rdd2;
model GroundPatchFlight "Hover at the requested geographic location"
  extends InteractiveFlight(
    redeclare replaceable model Environment=Rumoca.Simulation.Robotics.GroundPatchWorld,
    world(sceneryPageSize=64,patch=groundPatch),
    final airborneStart=true);
  input Real groundPatch[5]=zeros(5);
  output Real sceneryRadius(unit="m")=1.4;
end GroundPatchFlight;
