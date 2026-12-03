within Rumoca.Systems.Submarine.Piccard;
model System "Piccard sampling the water at the hull and its seven propulsors"
  extends Rumoca.Simulation.PartialSystem(final nSites=8);
  Plant plant(ambientVelocity=water[1,:],ambientWind=air[1,:],
    ambientPressure=Rumoca.Marine.Wreck.rho*Rumoca.Marine.Wreck.g*max(0,surface[1]-sites[1,3]),
    centerElevation=surface[1],propElevation=surface[2:8],useWreckContact=false,floorElevation=terrain[1],
    windSpeed=sqrt(sum(air[1,:].^2)),windDirection=atan2(air[1,2],air[1,1]+1e-12),
    sensor=zeros(91),navigationUp=0,navigationUpValid=0,elevationRanges=zeros(100),manual=1,pilot=zeros(4));
equation
  sites[1,:]=plant.position;
  sites[2:8,:]=plant.propPosition;
end System;
