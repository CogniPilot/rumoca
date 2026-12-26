within RumPakStd.Entities.Piccard;
model System "Piccard sampling the water at the hull and its six propulsors"
  extends Rumoca.Simulation.Robotics.WindWaterSystem(final nSites=7,
    spawn(positionENU=Plant.homePosition,heading=0));
  // The world's water reaches the plant as its mapped current (coverage flag, then ENU
  // velocity), the same input a host uses to supply a mapped current, so the plant adds
  // its own wave orbital on top. The world's surface height offsets the plant's sea at the
  // hull and at each propulsor. Pressure and the floor come from the plant's own sea and
  // bathymetry.
  Plant plant(spawnPosition=spawn.positionENU,spawnHeading=spawn.yawENU,
    mappedCurrent=cat(1,{1},water[1,:]),
    hullSurfaceOffset=surface[1],propSurfaceOffset=surface[2:7],
    windSpeed=sqrt(sum(air[1,:].^2)),windDirection=atan2(air[1,2],air[1,1]+1e-12),
    sensor=zeros(91),navigationUp=0,navigationUpValid=0,elevationRanges=zeros(100),manual=1,pilot=zeros(4),
    // A lone system: no host traffic, peers or scan contacts, no flood, automatic trim,
    // position mode.
    animalTraffic=zeros(10,9),animalJoints=zeros(10,4),stationCurrent=zeros(6,4),
    scanConstraints=zeros(8,10),peerCruisers=zeros(9,14),peerLiftStates=zeros(9,2),
    flood=0,ballastTrim=-1,manualMode=0,attitudePilot=zeros(2));
equation
  sites[1,:]=plant.position;
  sites[2:7,:]=plant.propPosition;
  // The plant's orientation is its body (forward, port, up) to ENU quaternion, scalar first;
  // it is integrated, so the rendered pose is its normalized value.
  rendered.pose.q=Rumoca.LieGroups.SO3.Quat.normalize(plant.orientation);
end System;
