// SPDX-License-Identifier: Apache-2.0
within Trainer;
function point "Airframe surface station in downstream, spanwise, upward axes"
  input Real x[:];input Integer surface;
  input Real eta "Span fraction, -1 to 1 for horizontal surfaces, 0 to 1 for fin";
  input Real s "Local chord fraction";input Real side=0 "Upper +1, camber line 0, lower -1";
  input Real tailIncidence=0 "Tail nose-up angle [rad]";
  output Real p[3];
protected
  Real b,S,d,m,t,L,r,h,v,area,span,chord,offset,z,camber,thick,arm;
algorithm
  (b,S,d,m,t,L,r,h,v):=dimensions(x);
  arm:=0.60*L;
  area:=if surface==1 then S else if surface==2 then h*S*(S/b)/arm else v*S*b/arm;
  span:=if surface==1 then b else if surface==2 then sqrt(4*area) else sqrt(1.6*area);
  chord:=(area/span)*(1-0.4*abs(eta))/0.8;
  offset:=(if surface==1 then 0 else arm)+0.1*abs(eta)*span+(s-0.25)*chord;
  camber:=if surface<>1 then 0 else if s<0.4 then m/0.16*(0.8*s-s*s) else m/0.36*(0.2+0.8*s-s*s);
  thick:=if s==0 or s==1 then 0 else 5*(if surface==1 then t else 0.10)*(.2969*sqrt(s)-.126*s-.3516*s^2+.2843*s^3-.1036*s^4);
  z:=chord*(camber+side*thick);
  if surface==3 then
    p:={offset,z,eta*span};
  else
    p:={offset,eta*span/2*cos(if surface==1 then d else 0),
      z+(if surface==1 then 0.55+abs(eta)*span/2*sin(d) else 0.18-(s-0.25)*chord*tan(tailIncidence))};
  end if;
end point;
