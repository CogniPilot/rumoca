within Rumoca.Simulation.Robotics;
model GroundPatchWorld "Terrain samples in a moving contact frame"
  extends Rumoca.Simulation.Robotics.EarthWorld(
    nData=8, redeclare function air = wind,
    redeclare function terrain = ground,
    redeclare function surface = ground);
  input Real patch[5]=zeros(5) "Local support plane, east north height and two slopes";

  function wind
    extends Rumoca.Simulation.Core.Fields.VectorField;
  algorithm
    v := data[1:3];
  end wind;

  function ground "Tangent plane of the streamed elevation triangle under the vehicle"
    extends Rumoca.Simulation.Core.Fields.ScalarField;
  algorithm
    value := data[6]+(r[1]-data[4])*data[7]+(r[2]-data[5])*data[8];
  end ground;
equation
  data = cat(1,weatherWind,patch);
end GroundPatchWorld;
