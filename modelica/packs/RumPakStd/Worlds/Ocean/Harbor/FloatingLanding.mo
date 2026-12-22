within RumPakStd.Worlds.Ocean.Harbor;
model FloatingLanding "Pile-guided landing with one heave degree of freedom"
  input Real level "Incident water averaged over the waterplane, ENU [m]";
  parameter Real freeboard=.54,frequency=4.6,damping=.72;
  parameter Real low=-1.35,high=3.32 "Bottom and guide stops [m]";
  output Real deck(start=.84,fixed=true),speed(start=0,fixed=true);
  output Real boxes[18,7]=jetty(deck,piles);
  output Real panels[2,13] "Pontoon and gangway for convex contact";
protected
  final parameter Real piles[8,7]=jettyPiles();
equation
  der(deck)=speed;
  // Linear hydrostatic stiffness / effective mass, including added water
  // mass. Stops resist further immersion or lift without clipping the sea.
  der(speed)=frequency^2*(min(high,max(low,level+freeboard))-deck)-2*damping*frequency*speed
    +160*(max(0,low-deck)-max(0,deck-high));
  panels[1,:]={36.65,17.6,deck,43.35,17.6,deck,36.65,19.7,deck,43.35,19.7,deck,.76};
  panels[2,:]={39,25.46-gangwayReach(deck),deck,41,25.46-gangwayReach(deck),deck,39,25.46,.84,41,25.46,.84,.18};
end FloatingLanding;
