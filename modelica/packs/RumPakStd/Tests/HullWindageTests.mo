within RumPakStd.Tests;
model HullWindageTests "Apparent wind, immersion and moments on an exposed hull"
  model BeamWind
    extends Rumoca.Marine.Environment.HullWindage(dragArea={2,6},center={.5,0,1},airDensity=1.2,
      wind={0,5},velocity=zeros(3),omega=zeros(3),attitude=identity(3),heading=0,waterLevel=0);
  end BeamWind;
  BeamWind stationary;
  BeamWind moving(velocity={0,5,0});
  BeamWind turning(omega={0,0,2});
  BeamWind submerged(waterLevel=2);
  BeamWind reversed(wind={0,-10});
  BeamWind rotated(heading=Modelica.Constants.pi/2,attitude=[0,-1,0;1,0,0;0,0,1]);
  BeamWind headwind(wind=zeros(2),velocity={5,0,0});
  Real torso[6]=Rumoca.RigidBody.Aerodynamics.baseLoad({0,5,0},zeros(3),
    [0,-1,0;1,0,0;0,0,1],zeros(3),{0,0,.24},{.68,.42,.19});
initial equation
  assert(max(abs(torso-{0,10.4125,0,0,2.499,0}))<1e-8,"World force and local overturning moment");
  assert(max(abs(RumPakStd.Entities.Humanoid.Microduck.airLoad(
    {0,5,0},zeros(3),identity(3),zeros(3),1)))<1e-8,"Immersed robot must shed air loads");
  assert(max(abs(stationary.wrench-{0,90,0,-90,0,45}))<1e-8,"Beam wind must cause leeway, heel and yaw");
  assert(max(abs(moving.wrench))<1e-8,"Moving with the air cancels the load");
  assert(abs(turning.wrench[2]-57.6)<1e-8,"Include the velocity at the pressure center");
  assert(max(abs(submerged.wrench))<1e-8,"An immersed profile has no windage");
  assert(max(abs(reversed.wrench+4*stationary.wrench))<1e-8,"Drag is signed and quadratic");
  assert(max(abs(rotated.wrench-{0,30,0,-30,0,0}))<1e-8,"Heading selects frontal drag and rotates the moment arm");
  assert(max(abs(headwind.wrench-{-30,0,0,0,-30,0}))<1e-8,"Cruising through still air produces drag and pitch");
end HullWindageTests;
