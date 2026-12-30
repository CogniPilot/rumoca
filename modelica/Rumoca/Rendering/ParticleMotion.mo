within Rumoca.Rendering;
model ParticleMotion "Size, fade, rotation and drift of a short-lived visual effect in ENU"
  input Real kind "0 smoke, 1 condensation, 2 fireball, 3 sparks, 4 flash, 5 flare, 6 glint, 7 exhaust";
  input Real age(unit="s");
  input Real seed "Stable sample index";
  input Real intensity "Normalized source power";
  output Real diameter(unit="m"), opacity, angle(unit="rad");
  output Real east(unit="m"), north(unit="m"), height(unit="m");
  output Real carry(unit="s") "Displacement per unit of inherited source velocity";
protected
  Real a, b, c, t, life, u, spread, speed, gravity, drag, strength, drift;
equation
  a=sin(seed*71.23+0.73);
  b=cos(seed*54.17+1.75);
  c=sin(17.37*seed+0.62);
  t=max(0,age);
  strength=min(1,max(0,intensity));
  life=noEvent((1+0.21*b)*(if kind<0.5 then 3.3 else if kind<1.5 then 2.6 else
    if kind<2.5 then 0.66 else if kind<3.5 then 0.40 else if kind<4.5 then 0.105 else
    if kind<5.5 then 1.85 else if kind<6.5 then 1.15 else 0.16));
  u=min(1,t/life);
  speed=noEvent(if kind<1.5 then 0.55 else if kind<2.5 then 11 else if kind<3.5 then 32
    else if kind<4.5 then 0 else if kind<6.5 then 24 else 0);
  gravity=noEvent(if kind<1.5 then -0.78 else if kind<2.5 then -5 else 9.81);
  drag=noEvent(if kind<1.5 then 12 else if kind<3.5 then 2.75 else if kind<5.5 then 1.2 else 3);
  drift=(1-exp(-drag*t))/drag;
  carry=noEvent(if kind<1.5 or kind>=6.5 then 0 else drift);
  spread=speed*drift;
  east=spread*a;
  north=spread*b;
  height=spread*c-0.5*gravity*t*t;
  diameter=noEvent((1+0.24*c)*(if kind<0.5 then (1.15+6.1*strength)*(0.36+2.4*u) else
    if kind<1.5 then 0.64+5.4*u else if kind<2.5 then (1.2+9*strength)*(0.41+1.4*sqrt(u))
    else if kind<3.5 then 0.25+0.78*(1-u) else if kind<4.5 then 3.2+2.9*strength
    else if kind<5.5 then 3.9 else if kind<6.5 then 0.5 else 1.35+1.45*strength));
  opacity=noEvent(if age<0 then 0 else min(1,strength*(1-u)^2*
    (if kind<0.5 then 0.83 else if kind<1.5 then 0.53 else if kind<2.5 then 2.8 else 2.0)));
  angle=3.14*a+1.75*t*b;
end ParticleMotion;
