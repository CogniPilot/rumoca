within Rumoca.Marine.Powerboats;
model CruiserManeuvering "Independent gear and shaft commands, stern crossflow and running tabs"
  parameter Real aheadLimit=2900,asternLimit=1100,shaftPower=261000;
  parameter Real shaftTimeConstant(min=.01,unit="s")=.85;
  parameter Real tabArea=.105,tabY=.97,tabX=-3.74,tabZ=-.12 "Estimated geometry per flap, SI";
  parameter Real tabSpan=.375,tabDeadrise=21 "Span [m] and hinge inclination [deg]";
  final parameter Real tabChord=tabArea/tabSpan;
  parameter Real aftResistanceX=-2.35 "Low speed centre of lateral resistance aft of origin [m]";
  input Real throttle,helm,mode "Mode 0 linked drives, 1 opposed screws, 2 joystick twist";
  input Real automatic,manual[2] "Automatic running trim or individual flap angles [degrees down]";
  input Real surge,sway,yawRate,roll,pitch,depth[2],mass,enabled;
  output Real shafts[2](each start=0,each fixed=true),toe,steer,demand;
  output Real tabAngle[2](each start=0,each fixed=true),lift[2],drag[2];
  output Real resistance,planing;
  output Real tabForce[3],tabMoment[3],sideForce,sideX,twist;
protected
  constant Real rad=Modelica.Constants.pi/180;
  Real loadedLimit,speed,slow,turn,reverseForce,astern,forward,requested[2],relativeSway;
  Real tabDrop[2],spanRise[2],wettedFraction[2];
  Real gate,trim,bankError,goal[2],pressure[2];
equation
  speed=sqrt(surge^2+sway^2);
  slow=noEvent(max(0,min(1,(1.5-speed)/.7)));
  twist=noEvent(if mode>.5 and abs(throttle)<.008 then slow else 0);
  turn=twist*noEvent(max(-1,min(1,helm)));
  // Invert the static-thrust and power limits of the two disks to match
  // ahead thrust to the less efficient reverse screw in a neutral spin.
  astern=asternLimit*abs(turn);
  reverseForce=.55*min(16200*(astern/2900)^2,.14*shaftPower*(astern/2900)^3);
  forward=2900*max(sqrt(reverseForce/16200),(reverseForce/(.14*shaftPower))^(1/3));
  // The loaded engine cannot reach rated revolutions at bollard pull.
  // Approximate the advance-speed envelope of the 350 hp installation.
  // Fit the low-speed advance curve to the 320 trial (20 mph at 10.2 s,
  // 30 mph at 17.4 s). Keep the cruise and rated-speed envelope intact.
  loadedLimit=aheadLimit*min(1,.555+.02225*max(0,surge)+.065*max(0,1-max(0,surge)/9));
  requested=if noEvent(twist>0) then
    (if noEvent(turn>=0) then {-astern,forward} else {forward,-astern})
    else fill(noEvent(if throttle>=0 then min(loadedLimit,aheadLimit*throttle) else asternLimit*throttle),2);
  planing=noEvent(max(0,min(1,(surge-6.5)/6.25)));
  resistance=((1-planing)*(157*abs(surge)+270)+planing*((30.7+.825*max(0,surge-15.2))*abs(surge)+38))*surge;
  demand=noEvent(if twist>0 then .5*(astern+forward)/aheadLimit else throttle);
  for i in 1:2 loop
    der(shafts[i])=(enabled*requested[i]-shafts[i])/(shaftTimeConstant*(1-.46/.85*twist));
  end for;
  steer=helm*(1-twist);
  // Opposite steering adds a lateral component at the transom. Feedback
  // reduces lateral velocity at the helm, x = -.7 m, during joystick twist.
  toe=noEvent(if mode>1.5 then abs(turn)*max(0,min(.48,.31+2*turn*(sway-.7*yawRate))) else 0);
  sideX=aftResistanceX*slow;
  relativeSway=sway+sideX*yawRate;
  sideForce=-mass*(1.5-.45*slow+.45*abs(relativeSway))*relativeSway;

  // Automatic leveling yields to bank in a turn. The 25 mph transition
  // and bank response are estimates for the twin sterndrive cruiser.
  gate=noEvent(max(0,min(1,(surge-9.5)/3.3)));
  trim=gate*max(0,1.8-.095*max(0,surge-11)-.55*pitch/rad);
  bankError=roll+atan(.31*surge*yawRate/9.80665);
  for i in 1:2 loop
    goal[i]=noEvent(max(0,min(12,if automatic>.5 then trim-(3-2*i)*gate*.28*bankError/rad else manual[i])));
    der(tabAngle[i])=noEvent(max(-6,min(6,(goal[i]-tabAngle[i])/.45)));
    // Integrate the immersed width at quarter and three-quarter chord.
    // The inboard edge and deployed trailing edge can still be wet with
    // the centre of the hinge clear of the undisturbed surface.
    spanRise[i]=max(.005,tabSpan*abs(sin(tabDeadrise*rad+(3-2*i)*roll)*cos(pitch)));
    tabDrop[i]=tabChord*(cos(tabDeadrise*rad+(3-2*i)*roll)*cos(pitch)*sin(tabAngle[i]*rad)
      -sin(pitch)*cos(tabAngle[i]*rad));
    wettedFraction[i]=noEvent(.5*(max(0,min(1,.5+(depth[i]+.25*tabDrop[i])/spanRise[i]))
      +max(0,min(1,.5+(depth[i]+.75*tabDrop[i])/spanRise[i]))));
    pressure[i]=.5*1025*max(0,surge-(3-2*i)*tabY*yawRate)^2*wettedFraction[i];
    // Brown's incremental lift slope uses degrees. Resolve the inclined
    // pressure load into vertical lift and aft drag.
    lift[i]=pressure[i]*tabArea*.046*tabAngle[i];
    drag[i]=lift[i]*tan(tabAngle[i]*rad);
  end for;
  tabForce={-sum(drag),0,sum(lift)};
  tabMoment=cross({tabX,tabY,tabZ},{-drag[1],0,lift[1]})+cross({tabX,-tabY,tabZ},{-drag[2],0,lift[2]});
end CruiserManeuvering;
