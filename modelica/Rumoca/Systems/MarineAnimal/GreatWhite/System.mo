within Rumoca.Systems.MarineAnimal.GreatWhite;
model System "World-coupled GreatWhite"
  extends Rumoca.Simulation.PartialSystem(final nSites=1);
  extends Rumoca.Simulation.Interfaces.Entity;
  parameter Real initialPosition[3](each unit="m")={0,0,-2};
  Real position[3](start=initialPosition,each fixed=true),yaw(start=0,fixed=true);
  Plant plant(east=position[1],north=position[2],z=position[3],heading=yaw,surface=surface[1],
    current=water[1,1:2],boatLoad=zeros(3),desiredSpeed=1,desiredPitch=0,desiredHeading=0,
    drive=0,bankCommand=0,sprint=0,burst=0,breachRecruitment=0);
equation
  sites[1,:]=position;
  der(position)={plant.velocity[1],plant.velocity[2],plant.x[2]};
  der(yaw)=plant.x[9];
  // Heading counterclockwise from east (the plant projects the current with cos(heading) on
  // east), pitch x[3] nose up, bank[1] starboard down.
  rendered.pose.r=position;
  rendered.pose.q=Rumoca.Simulation.Interfaces.headingPitchRollToQuat(yaw,plant.x[3],plant.bank[1]);
  rendered.nLinks=0;
end System;
