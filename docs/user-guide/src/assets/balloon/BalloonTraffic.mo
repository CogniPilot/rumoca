model BalloonTraffic "Wind drift and altitude PID with image-based aircraft avoidance"
  parameter Real ceiling=82 "Maximum height of the envelope top, metres above the field";
  constant Real span=12 "Known aircraft wingspan [m]";
  constant Real focal=160 "Camera focal length [pixels]";
  input Real imageWidth(start=0), imageElevation(start=0), imageOffset(start=0)
    "Detected span and centre offsets from the principal point [pixels]";
  input Real cruise(start=35) "Requested basket altitude [m]";
  input Real avoid(start=1) "Enable camera-based altitude avoidance";
  Real clock(start=0,fixed=true), basket(start=4,fixed=true), climb(start=0,fixed=true);
  Real drift(start=0,fixed=true), lift(start=0,fixed=true), integral(start=0,fixed=true);
  Real rangeAhead, obstacleAltitude, lateral, target, command, raw, error, top, headroom;
  Real forward[6], across[6], planeHeight[6], clearance[6];
  constant Real crossing[6]={17,31,44,57,70,85};
  constant Real heights[6]={50,34,54,42,37,52};
  constant Real lanes[6]={1,-2,3,2,-1,1};
  discrete Integer outcome(start=0,fixed=true) "0 flying, 1 strike, 2 ceiling, 3 completed";
equation
  der(clock)=if outcome==0 then 1 else 0;
  der(drift)=if outcome==0 then 1.2+0.6*sin(clock/9) else 0;
  top=basket+20.6;
  headroom=ceiling-top;
  for i in 1:6 loop
    forward[i]=12*(crossing[i]-clock);
    across[i]=lanes[i]+0.06*forward[i];
    planeHeight[i]=heights[i];
    // Envelope and basket swept by a wingspan-sized aircraft footprint.
    clearance[i]=min((across[i]/13)^2+(forward[i]/9)^2+((planeHeight[i]-basket-11.5)/10.5)^2,
      (across[i]/7)^2+(forward[i]/5)^2+((planeHeight[i]-basket-1.5)/3)^2);
  end for;
  rangeAhead=span*focal/max(1,imageWidth);
  obstacleAltitude=basket+2.1+imageElevation*rangeAhead/focal;
  lateral=imageOffset*rangeAhead/focal;
  // The observer holds its last short-range measurement while the wings leave the image.
  target=if avoid>0.5 and imageWidth>0 and rangeAhead<165 and abs(lateral)<18 then
    (if obstacleAltitude>=cruise+10 or obstacleAltitude+7+20.6>ceiling-2
     then max(2,min(cruise,obstacleAltitude-26)) else max(cruise,obstacleAltitude+7))
    else cruise;
  error=target-basket;
  raw=0.34*error+integral-1.25*climb;
  command=max(-3.8,min(3.8,raw));
  der(integral)=if outcome==0 then 0.024*error+0.8*(command-raw) else 0;
  // Burner/vent response with a thermal lag and vertical drag.
  der(lift)=if outcome==0 then (command-lift)/0.9 else 0;
  der(climb)=if outcome==0 then lift-0.48*climb else 0;
  der(basket)=if outcome==0 then climb else 0;
  when min(clearance)<1 or top>ceiling or clock>=90 then
    outcome=if min(clearance)<1 then 1 elseif top>ceiling then 2 else 3;
  end when;
end BalloonTraffic;
