within Rumoca.Rendering;
model ParticleSample "Shared baked sRGB and alpha for small scattered effects"
  input Real kind "Steam, smoke, flare, fireball, impact mark, glint";
  input Real x, y "Coordinates in the unit disc";
  output Real red, green, blue, opacity;
protected
  Real r, envelope, cloud, a, b, c, d, glow, edge, heat, soot, fleck, star, torn, chip;
equation
  r=sqrt(x*x+y*y);
  envelope=max(0,1-r*r);
  a=sin(6*x+1.74*sin(7*y+1.22))*sin(5*y-1.63*sin(4.9*x));
  b=sin(19*x-13*y+1.8*a)*sin(15*y+11*x+2.5*a);
  c=sin(38*y-36*x-4*b)*sin(49*x+40*y-2*a);
  d=sin(105*x-18*y+c)*sin(111*y+15*x-1.2*b);
  cloud=min(1,max(0,0.63+0.31*a+0.22*b+0.13*c+0.06*d));
  glow=min(1,exp(-r*r*110)*1.4+exp(-r*r*14)*0.71);
  edge=r+0.14*a+0.061*b+0.047*c+0.022*d;
  heat=min(1,max(0,1.18-r+0.6*a+0.36*b+0.25*c+0.12*d));
  // Torn paint and a broken bare-metal edge around a deep, dark centre.
  torn=r+0.034*a+0.039*b+0.024*c+0.039*d;
  soot=max(0,min(1,(0.302-torn)*36));
  chip=max(0,min(1,(0.46-torn+0.155*d+0.061*b)*25));
  fleck=(1-soot)*max(0,min(1,1-abs(torn-0.326)*14)+chip*0.39)
    *(0.63+0.23*c+0.11*d);
  star=exp(-1400*x*x-13*y*y)+exp(-800*y*y-7*x*x);
  red=noEvent(if kind<0.5 then 0.80+0.19*cloud else
    if kind<1.5 then 0.09+0.26*cloud else
    if kind<2.5 then 1 else
    if kind<3.5 then min(1,0.29+2.2*heat) else
    if kind<4.5 then 0.043-0.039*soot+fleck else
    0.84+0.16*glow);
  green=noEvent(if kind<0.5 then 0.82+0.17*cloud else
    if kind<1.5 then 0.085+0.25*cloud else
    if kind<2.5 then 0.40+0.60*glow else
    if kind<3.5 then 0.085+0.91*heat^2 else
    if kind<4.5 then 0.039-0.035*soot+fleck else
    0.91+0.09*glow);
  blue=noEvent(if kind<0.5 then 0.85+0.15*cloud else
    if kind<1.5 then 0.09+0.23*cloud else
    if kind<2.5 then 0.08+0.92*glow*glow else
    if kind<3.5 then 0.02+0.73*heat^4 else
    if kind<4.5 then 0.035-0.029*soot+fleck else
    1);
  opacity=noEvent(if kind<0.5 then cloud*envelope*envelope*0.49 else
    if kind<1.5 then cloud*envelope*envelope*0.94 else
    if kind<2.5 then envelope*min(1,glow*1.3+0.22*exp(-3*r*r)) else
    if kind<3.5 then min(1,envelope*max(0,1-edge)*3.6*min(1,0.56+cloud)) else
    if kind<4.5 then min(1,envelope*envelope*(0.38+0.45*cloud)+soot+fleck+0.43*chip) else
    envelope*min(1,glow+star));
end ParticleSample;
