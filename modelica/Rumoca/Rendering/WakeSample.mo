within Rumoca.Rendering;
model WakeSample "One sample along a body-attached flame, separate from the smoke in the world"
  input Real motor "Zero for a damaged surface, one for a bright exhaust";
  input Real fraction "Zero at the emitter and one at the tip";
  input Real seed "Stable source index";
  input Real level "Percent of part intact or motor power from zero to one";
  input Real speed(unit="m/s");
  output Real forward(unit="m"), left(unit="m"), up(unit="m");
  output Real diameter(unit="m"), opacity, angle(unit="rad");
  output Real smoke, hot, plume "Smoke strength, hot point and flame length";
protected
  Real t, a, b, c, draft, flicker, power, bend;
equation
  t=max(0,min(1,fraction));
  a=sin(2.31*seed+time*31-13*t);
  b=sin(9.13*seed+time*47-19*t+1.52*a);
  c=cos(0.416*seed+time*14-11*t);
  draft=min(1,max(0,speed/180));
  power=noEvent(if motor>0 then max(0,min(1,level)) else min(1,max(0,(35-level)/33)));
  smoke=noEvent(if motor>0 then power else min(1,max(0,(73-level)/68)));
  flicker=0.89+0.079*sin(18*time+seed)+0.044*cos(42*time+6*seed);
  plume=noEvent(if motor>0 then 2.85*power*flicker else (1.24+3.1*draft)*flicker*(0.55+0.45*power));
  bend=noEvent(if motor>0 then 0.012*t else (0.09+0.14*t)*t);
  forward=-t*plume;
  left=bend*(0.60*a+0.38*c);
  up=bend*(0.65*b+0.4*a)+noEvent(if motor>0 then 0 else (1-draft)*t*1.28);
  diameter=noEvent(if motor>0 then (0.29+0.13*sin(8*t)^2)*(1-0.77*t)
    else (0.93+0.27*a+0.19*b+0.33*power)*(1-0.63*t));
  opacity=power*(1-t)^0.74*noEvent(if motor>0 then 1.15+0.22*a
    else 0.71+0.17*a+0.13*b+0.10*c);
  angle=seed+2.01*a+3.27*b;
  hot=noEvent(if motor>0 then power*flicker else 0);
end WakeSample;
