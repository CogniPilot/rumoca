within Rumoca.Rendering;
model ImpactView "Transient camera offset for a local impact, evaluated at presentation time"
  input Real age(unit="s") "Time since the impact in simulation seconds";
  input Real strength "Normalized impulse, zero for an inactive view";
  input Real side "Left (+1) to right (-1)";
  input Real health "Remaining vehicle points, 0 to 100";
  input Real integrity "Lowest remaining part points, 0 to 100";
  output Real pitch(unit="rad"), yaw(unit="rad"), roll(unit="rad");
  output Real right(unit="m"), up(unit="m"), back(unit="m");
protected
  Real vibration, buffet, flutter;
  Real t(unit="s"), envelope, lateral, rebound, shudder, shock, heavy;
equation
  t=max(0,min(1.25,age));
  envelope=noEvent(if age<0 or age>=0.65 then 0 else
    min(1,max(0,strength))*exp(-6.2*t)*(1-(t/0.65)^2)^2);
  // The large impulse first kicks the camera and then flexes the mount.
  // A light strike has only the short rattle.
  heavy=max(0,min(1,(strength-0.5)*2));
  shock=noEvent(if age<0 then 0 else heavy*exp(-2.55*t)*(1-(t/1.25)^2)^2);
  lateral=noEvent(if abs(side)<0.1 then 0.54 else min(1,max(-1,side)));
  rebound=sin(36*t+0.86);
  shudder=sin(58*t)+0.34*sin(71*t);
  // Uneven buffeting lasts until a repair, loss or pilot change. The phase
  // follows the game clock even when a new impulse starts.
  vibration=noEvent(if health<=0 then 0 else max(0,min(1,max((54-health)/28,(35-integrity)/30))));
  buffet=vibration*(0.61*sin(27.3*time)+0.32*sin(39.4*time+0.6)+0.23*cos(11.1*time));
  flutter=vibration*(0.65*cos(18.1*time)+0.38*sin(55.7*time)+0.21*sin(8.3*time));
  pitch=0.010*buffet+envelope*(0.026*rebound+0.008*shudder)
    +shock*(0.063*cos(21*t)+0.027*sin(49*t));
  yaw=0.006*flutter+lateral*(0.021*envelope*cos(41*t)+0.051*shock*cos(28*t+0.3));
  roll=0.016*flutter+0.004*buffet+envelope*(0.042*lateral*rebound+0.012*shudder)
    +shock*(0.118*lateral*cos(18*t)+0.036*sin(47*t));
  right=0.005*flutter+lateral*(0.016*envelope*cos(32*t)+0.029*shock*sin(23*t));
  up=0.009*buffet-0.020*envelope*(rebound-0.21*shudder)+0.039*shock*sin(31*t);
  back=0.004*flutter+0.033*envelope*cos(27*t)+0.061*shock*cos(16*t);
end ImpactView;
