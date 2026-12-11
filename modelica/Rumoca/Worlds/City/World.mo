within Rumoca.Worlds.City;
model World "A downtown junction with two-way streets and marked crossings"
  extends Rumoca.Simulation.PartialEnvironment(final nObstacles=4, final obstacles=Rumoca.Worlds.City.Layout.blocks);
  parameter Real windENU[3](each unit="m/s")=zeros(3) "Uniform ambient wind";
  SignalController signals "Traffic signals for the central junction";
equation
  for i in 1:nSites loop
    terrain[i]=Layout.elevation(sites[i,1],sites[i,2]);
    surface[i]=terrain[i];
    air[i,:]=windENU;
    water[i,:]=zeros(3);
  end for;
  annotation(Documentation(info="<html><p>The origin is the center of the junction. The world supplies dry ground: the road, and the sidewalks and blocks raised by the curb height beyond each curb line. The four blocks behind the building frontage are solid boxes for collision.</p></html>"));
end World;
