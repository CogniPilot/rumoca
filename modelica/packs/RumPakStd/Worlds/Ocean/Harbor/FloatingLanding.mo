within RumPakStd.Worlds.Ocean.Harbor;
model FloatingLanding "Pile-guided landing with one heave degree of freedom"
  input Real level "Incident water averaged over the waterplane, ENU [m]";
  parameter Real freeboard=.54,frequency=4.6,damping=.72;
  parameter Real low=-1.35,high=3.32 "Bottom and guide stops [m]";
  output Real deck(start=.84,fixed=true),speed(start=0,fixed=true);
  output Real boxes[18,7]=jetty(deck,piles);
  output Real panels[2,13] "Pontoon and gangway for convex contact";
  Rumoca.Simulation.Robotics.ObstacleBoxesPort collider(nBoxes=18);
protected
  final parameter Real piles[8,7]=jettyPiles();
  // At the hinge height the gangway has its maximum horizontal reach.
  final parameter Real widestBoxes[18,7]=jetty(.84,piles);
  final parameter Real halfBounds[18,3]={Rumoca.Collision.yawBoxHalfBounds(widestBoxes[i,:]) for i in 1:18};
  final parameter Real planarBounds[2,2]={
    {min(widestBoxes[:,axis]-halfBounds[:,axis]) for axis in 1:2},
    {max(widestBoxes[:,axis]+halfBounds[:,axis]) for axis in 1:2}};
  Real reach=gangwayReach(deck);
equation
  der(deck)=speed;
  // Linear hydrostatic stiffness / effective mass, including added water
  // mass. Stops resist further immersion or lift without clipping the sea.
  der(speed)=frequency^2*(min(high,max(low,level+freeboard))-deck)-2*damping*frequency*speed
    +160*(max(0,low-deck)-max(0,deck-high));
  panels[1,:]={36.65,17.6,deck,43.35,17.6,deck,36.65,19.7,deck,43.35,19.7,deck,.76};
  panels[2,:]={39,25.46-reach,deck,41,25.46-reach,deck,39,25.46,.84,41,25.46,.84,.18};
  collider.boxes=boxes;
  collider.planarBounds=planarBounds;
  collider.velocities[1,:]=zeros(3);
  collider.velocities[2,:]={0,0,speed};
  collider.velocities[3:10,:]=zeros(8,3);
  for i in 1:8 loop
    collider.velocities[10+i,:]=(i-.5)/8*{0,(deck-.84)*speed/reach,speed};
  end for;
end FloatingLanding;
