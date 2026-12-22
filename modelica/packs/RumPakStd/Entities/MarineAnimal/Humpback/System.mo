within RumPakStd.Entities.MarineAnimal.Humpback;
model System "World-coupled Humpback"
  extends Rumoca.Simulation.Robotics.PartialSystem(final nSites=1);
  Real water[nSites,3]={world.water(sites[i,:],time,worldData) for i in 1:nSites} "Water velocity at each site [m/s]";
  Real surface[nSites]={world.surface(sites[i,:],time,worldData) for i in 1:nSites} "Free-surface height at each site [m]";
  Real terrain[nSites]={world.terrain(sites[i,:],time,worldData) for i in 1:nSites} "Terrain height at each site [m]";
  extends Rumoca.Simulation.Robotics.Body;
  Plant plant(surface=surface[1],current=water[1,1:2],bottomAhead=terrain[1],clock=time,
    boatLoad=zeros(3),pilot=zeros(4),bankCommand=0,directDrive=0,actuators=zeros(5),
    behaviorOffset=0,encounter=zeros(6),burst=1,strokeGain=1);
equation
  sites[1,:]=plant.x[1:3];
  // Yaw x[10] counterclockwise from east, body pitch x[6] nose up, bank x[12] port down (a
  // positive bank tilts the fin lift toward the left: der(x[15]) gains lift*sin(x[12]), and
  // x[15] is the leftward velocity), so the starboard-down roll is -x[12].
  rendered.pose.r=plant.x[1:3];
  rendered.pose.q=Rumoca.Simulation.Robotics.headingPitchRollToQuat(plant.x[10],plant.x[6],-plant.x[12]);
  rendered.nLinks=0;
end System;
