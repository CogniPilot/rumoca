within RumPakStd.Worlds.Ocean.Harbor;
model FloatingLanding "Pile-guided landing with one heave degree of freedom"
  import Heave=Rumoca.Marine.Harbor.LandingHeave;
  input Real level "Incident water averaged over the waterplane, ENU [m]";
  parameter Real freeboard=Heave.freeboard,frequency=Heave.frequency,damping=Heave.damping;
  parameter Real low=Heave.low,high=Heave.high "Bottom and guide stops [m]";
  output Real deck(start=.84,fixed=true),speed(start=0,fixed=true);
  output Real boxes[18,7]=jetty(deck,piles);
  output Real panels[2,13] "Pontoon and gangway for convex contact";
  Rumoca.Simulation.Robotics.ObstacleBoxesPort collider(final nBoxes=9);
protected
  final parameter Real piles[8,7]=jettyPiles();
  Real reach=gangwayReach(deck);
equation
  der(deck)=speed;
  der(speed)=Heave.acceleration(deck,speed,Heave.equilibrium(level,freeboard,low,high),
    frequency,damping,low,high);
  panels[1,:]={36.65,17.6,deck,43.35,17.6,deck,36.65,19.7,deck,43.35,19.7,deck,.76};
  panels[2,:]={39,25.46-reach,deck,41,25.46-reach,deck,39,25.46,.84,41,25.46,.84,.18};
  collider.boxes[1,:]=boxes[2,:];
  collider.boxes[2:9,:]=boxes[11:18,:];
  collider.velocities[1,:]={0,0,speed};
  for i in 1:8 loop
    collider.velocities[1+i,:]=(i-.5)/8*{0,(deck-.84)*speed/reach,speed};
  end for;
end FloatingLanding;
