within RumPakStd.Entities.F16;
model ArcadeMotion "One game tick for a short-lived projectile in the local ENU frame"
  input Real interval(unit="s");
  input Real forwardEast, forwardNorth, forwardUp;
  input Real markerEast, markerNorth, markerUp "Unit vector to the selected game marker";
  input Real homing "One for an active arcade lock";
  input Real rocket "One for an AIM-9X game piece";
  input Real carrierEast, carrierNorth, carrierUp "Velocity of the game actor at release";
  input Real number "Stable game piece id";
  input Real flaring "A game decoy is available on the selected actor";
  input Real chasingFlare "This piece already took a decoy";
  output Real keepMarker "Zero means coast without selecting another actor";
  output Real diverted "Use the temporary game decoy";
  output Real portForward, portLeft, portUp "Mounted visual origin in body coordinates";
  output Real dx(unit="m"), dy(unit="m"), dz(unit="m");
  output Real nextEast, nextNorth, nextUp;
  output Real glow "Visual brightness of the game exhaust";
  output Real smoke "Additional time for a fading trail after the visible flame";
  output Real radius(unit="m"), lifetime(unit="s"), points;
protected
  Real centered, edge, roll, release, drift;
  Real steering, x, y, z, norm, travel;
equation
  portForward=Rig.arcadePort[1];
  portLeft=Rig.arcadePort[2];
  portUp=Rig.arcadePort[3];
  // Score an arcade turn using only the current game marker. Each piece
  // gets one stable draw so replay and display cadence cannot reroll a miss.
  centered=forwardEast*markerEast+forwardNorth*markerNorth+forwardUp*markerUp;
  roll=37*number-100*noEvent(floor(0.37*number));
  edge=noEvent(if time<0.001 and centered<0.94 and roll<45 then 1 else 0);
  // Chaff interrupts the acquisition display in AirMatchPilot. A flare
  // can trade an already released piece for a harmless moving light.
  diverted=noEvent(if homing>0 and flaring>0 and roll<25 then 1 else 0);
  keepMarker=noEvent(if homing<0.5 or centered<0.66 or edge>0 or
    diverted>0 or chasingFlare>0 then 0 else 1);
  // Ease away from the moving wing before the normal game animation.
  release=min(1,((time+interval/2)/0.47)^2);
  steering=rocket*max(keepMarker,chasingFlare)*release*min(0.35,2.9*interval);
  x=forwardEast+steering*(markerEast-forwardEast);
  y=forwardNorth+steering*(markerNorth-forwardNorth);
  z=forwardUp+steering*(markerUp-forwardUp);
  norm=sqrt(max(1e-12,x*x+y*y+z*z));
  nextEast=x/norm;
  nextNorth=y/norm;
  nextUp=z/norm;
  travel=interval*((1-rocket)*740+rocket*470*release);
  drift=interval*rocket*(1-release);
  dx=nextEast*travel+carrierEast*drift;
  dy=nextNorth*travel+carrierNorth*drift;
  dz=nextUp*travel+carrierUp*drift;
  // Presentation only. The flame goes out before the last wisps.
  glow=rocket*min(1,max(0,(6.5-time)/1.1));
  smoke=rocket*min(1,max(0,(7.1-time)/1.6));
  radius=9+13*rocket;
  lifetime=noEvent(if rocket>0 then 20 else 1.38);
  points=1+35*rocket;
  annotation(Documentation(info="<html><p>Low-fidelity model for game purposes only. Unsuitable for flight training, operational planning, weapons evaluation, or real-world use.</p></html>"));
end ArcadeMotion;
