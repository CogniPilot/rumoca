within Rumoca.Rendering;
model BreakupView "Motion of a retired visual and the outside spectator camera"
  input Real age(unit="s") "Presentation seconds since the loss or camera cut";
  input Real piece "Zero for the central body, one-based surface number, negative while following";
  input Real eastSpeed(unit="m/s");
  input Real northSpeed(unit="m/s");
  input Real climb(unit="m/s");
  input Real clearance(unit="m");
  input Real seed "Stable event number";
  output Real east(unit="m"), north(unit="m"), up(unit="m");
  output Real roll(unit="rad"), pitch(unit="rad"), yaw(unit="rad");
  output Real viewEast(unit="m"), viewNorth(unit="m"), viewUp(unit="m");
  output Real fire, smoke, visible, rest, onGround;
protected
  Real landing, rolling, rise, rollOut, airborne, settle;
  Real t, drag, coast, v, offset, spin, azimuth, distance, turn, floorTravel, air;
equation
  t=max(0,age);
  v=seed*13.773+piece*7.49;
  drag=noEvent(if piece<0.5 then 0.17 else 0.50+0.13*sin(v));
  offset=noEvent(if piece<0.5 then 0 else 5.6+2.8*cos(v));
  // Preserve signed clearance. A hard impact can cross the terrain in one tick.
  floorTravel=clearance-0.5;
  rise=climb+offset*sin(3*v);
  landing=noEvent(if floorTravel<=0 then 0 else (rise+sqrt(max(0,rise^2+19.62*floorTravel)))/9.81);
  airborne=min(landing,t);
  rolling=max(0,t-landing);
  settle=min(1,rolling/0.42);
  rest=settle^2*(3-2*settle);
  onGround=noEvent(if t>=landing then 1 else 0);
  up=noEvent(if t>=landing then -floorTravel else rise*t-4.905*t*t);
  air=1-onGround;
  // Only coast freely before ground contact. Settle into a short skid.
  rollOut=(1-exp(-6*rolling))/6;
  coast=(1-exp(-drag*airborne))/drag+exp(-drag*airborne)*rollOut;
  east=(eastSpeed+offset*cos(v))*coast;
  north=(northSpeed+offset*sin(v))*coast;
  spin=noEvent(if piece<0.5 then 1.27 else 4.11+sin(v));
  roll=spin*coast*(0.83+0.6*sin(v));
  pitch=-spin*coast*(0.41+0.28*cos(v));
  yaw=spin*coast*(0.18+0.28*sin(2*v));
  fire=noEvent(if piece<0.5 then min(1,max(0,1.8-0.39*t)) else max(0,0.69-0.65*t));
  smoke=noEvent(if piece<0.5 then min(1,max(0,2-0.29*t)) else max(0,0.55-0.34*t));
  visible=noEvent(if piece<0.5 or air>0 or t<2 then 1 else 0);
  turn=noEvent(if piece<0 then 0.23*t else 0.28*min(4,t)+0.075*t);
  azimuth=atan2(northSpeed,eastSpeed)+2.39-turn;
  distance=noEvent(if piece<0 then 21+3*cos(0.53*t) else 15.7+14.5*(1-exp(-0.79*t)));
  viewEast=distance*cos(azimuth);
  viewNorth=distance*sin(azimuth);
  viewUp=max(2-clearance-up,distance*(0.18+0.12*sin(0.74*t)));
end BreakupView;
