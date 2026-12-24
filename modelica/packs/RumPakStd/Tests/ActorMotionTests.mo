within RumPakStd.Tests;
model ActorMotionTests "Swept pedestrian collisions and an animated passenger on a moving seat"
  constant Real thinWall[1,7]=[1,0,1,.06,3,1,0];
  constant Real rotatedWall[1,7]=[0,1,1,.06,3,1,Modelica.Constants.pi/2];
  constant Real lintel[1,7]=[1,0,2.4,.06,3,.3,0];
  Real slide[2]=RumPakStd.Entities.Pedestrian.walkStep({0,0},0,{5,1},thinWall,.2,1.72);
  Real turn[2]=RumPakStd.Entities.Pedestrian.walkStep({0,0},0,{1,5},rotatedWall,.2,1.72);
  Real under[2]=RumPakStd.Entities.Pedestrian.walkStep({0,0},0,{5,1},lintel,.2,1.72);
  RumPakStd.Entities.Pedestrian.Rider passenger(offset={1,0,.5},hike=time,
    mount(id=2,meshId=0,nLinks=0,pose(r={2*time,3,.2*time},q={cos(time/2),0,0,sin(time/2)})));
equation
  assert(abs(slide[1]-.74)<1e-7 and abs(slide[2]-1)<1e-7,"High-speed walk crossed or snagged on a thin wall");
  assert(abs(turn[2]-.74)<1e-7 and abs(turn[1]-1)<1e-7,"Yawed wall lost its contact normal");
  assert(abs(under[1]-5)<1e-7 and abs(under[2]-1)<1e-7,"Clear lintel blocked a walker");
  assert(abs(passenger.rendered.pose.r[2]-3-sin(time))<1e-5,"Passenger lost the rotating mount");
  assert(abs(passenger.rendered.pose.r[3]-.5-.2*time)<1e-5,"Seat failed to heave");
end ActorMotionTests;
