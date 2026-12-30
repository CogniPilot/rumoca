within RumPakStd.Entities.F16;
model ArcadeImpact "Project a game hit volume onto a painted part in forward, left, up coordinates"
  input Real forward, left, up "Closest point on the relative game path";
  input Real fromLeft, fromUp "Side of approach for nearly central hits";
  input Real number "Stable game event number";
  input Real rocket;
  output Real part "Paired wings and tails, fin, engine or body";
  output Real x, y, z "Closest point clamped to the selected panel for effects";
  output Real normalLeft, normalUp "Outward projection hint on that panel";
  output Real size, rotation "Scale and angle of the paint stamp";
  output Real loss "Game component points removed";
protected
  Real u, v, side, signY, signZ, width, leading, trailing;
  Real lateral "Offset for a glancing fuselage hit";
equation
  // Only the size and orientation of the paint vary with the event.
  u=0.618034*number-noEvent(floor(0.618034*number));
  v=0.371908*number-noEvent(floor(0.371908*number));
  side=noEvent(if abs(left)>0.05 then (if left<0 then 1 else 0)
    else if abs(fromLeft)>0.001 then (if fromLeft<0 then 1 else 0)
    else number-2*floor(0.5*number));
  signY=1-2*side;
  signZ=noEvent(if abs(up)>0.05 then (if up<0 then -1 else 1)
    else if fromUp<0 then -1 else 1);
  part=noEvent(if abs(left)>1.1 then (if forward< -3.3 and abs(left)<3 then 2+side else side)
    else if forward< -3.3 then (if up>1 then 4 else 5) else 6);
  width=min(4.29,max(1.41,abs(left)));
  leading=-0.53-0.82*(width-1.41);
  trailing=-2.88-0.17*(width-1.15);
  lateral=noEvent(if abs(left)>abs(up)+0.04 or
    (abs(left)+abs(up)<0.1 and abs(fromLeft)>abs(fromUp)) then 1 else 0);
  x=noEvent(if part<2 then min(leading,max(trailing,forward))
    else if part<4 then min(-5.25,max(-6.16,forward))
    else if part<5 then min(-5.43,max(-6.45,forward))
    else if part<6 then min(-3.3,max(-5.4,forward)) else min(6.5,max(-3.3,forward)));
  y=noEvent(if part<2 then signY*width else if part<4 then signY*min(2.5,width)
    else if part<5 then 0 else min(0.38,max(-0.38,left))*(1-lateral));
  z=noEvent(if part<4 then 0 else if part<5 then min(2.12,max(1.31,up))
    else lateral*min(0.37,max(-0.37,up)));
  normalLeft=noEvent(if part<4 then 0 else if part<5 then signY else signY*lateral);
  normalUp=noEvent(if part<4 then signZ else if part<5 then 0 else signZ*(1-lateral));
  size=noEvent(if rocket>0.5 then 0.205 else 0.051+0.031*v);
  rotation=6.28318530718*u;
  loss=noEvent(if rocket>0.5 then
    (if part<2 then 100 else if part<5 then 74 else if part<6 then 58 else 52)
    else if part<6 then 5 else 3);
  annotation(Documentation(info="<html><p>Low-fidelity visual effects for game purposes only. Unsuitable for flight training, operational planning, weapons evaluation, or real-world use.</p></html>"));
end ArcadeImpact;
