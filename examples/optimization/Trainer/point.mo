// SPDX-License-Identifier: Apache-2.0
within Trainer;
function point "Airframe surface station in downstream, spanwise, upward axes"
  input Real x[:];input Integer surface;
  input Real eta "Span fraction, -1 to 1 for horizontal surfaces, 0 to 1 for fin";
  input Real s "Local chord fraction";input Real side=0 "Upper +1, camber line 0, lower -1";
  input Real tailIncidence=0 "Tail nose-up angle [rad]";
  input Real bend[:]=zeros(0) "Half-span displacement sampled root to tip [m]";
  output Real p[3];
protected
  Integer left;
  Real station;
  Real b,S,d,m,t,L,r,h,v,area,span,chord,offset,z,camber,thick,arm,taper,aft,sparOffset;
algorithm
  (b,S,d,m,t,L,r,h,v):=dimensions(x);
  arm:=0.60*L;
  area:=if surface==1 then S else if surface==2 then h*S*(S/b)/arm else v*S*b/arm;
  span:=if surface==1 then b else if surface==2 then sqrt(4*area) else sqrt(1.6*area);
  taper:=if surface==1 then lower[10]+x[10]*(upper[10]-lower[10]) else 0.6;
  chord:=2*area/span*(1-(1-taper)*abs(eta))/(1+taper);
  offset:=(if surface==1 then 0 else arm)+0.1*abs(eta)*span+(s-0.25)*chord;
  aft:=if surface==1 then lower[11]+x[11]*(upper[11]-lower[11]) else 0;
  sparOffset:=if surface==1 then lower[12]+x[12]*(upper[12]-lower[12]) else 0;
  camber:=if surface==1 then Rumoca.Polynomials.splineEvaluate(knots,m*seedCamber+aft*aftMode,m*camberCurvature[:,1]+aft*camberCurvature[:,2],s) else 0;
  thick:=if side==0 then 0 else 0.5*Rumoca.Polynomials.splineEvaluate(thicknessKnots,(if surface==1 then t else 0.10)*seedThickness+sparOffset*sparMode,(if surface==1 then t else 0.10)*thicknessCurvature[:,1]+sparOffset*thicknessCurvature[:,2],sqrt(s));
  z:=chord*(camber+side*thick);
  if surface==3 then
    p:={offset,z,eta*span};
  else
    p:={offset,eta*span/2*cos(if surface==1 then d else 0),
      z+(if surface==1 then 0.55+abs(eta)*span/2*sin(d) else 0.18-(s-0.25)*chord*tan(tailIncidence))};
  end if;
  if surface==1 and size(bend,1)>1 then
    station:=abs(eta)*(size(bend,1)-1);
    left:=min(size(bend,1)-1,integer(station)+1);
    p[3]:=p[3]+bend[left]+(station-left+1)*(bend[left+1]-bend[left]);
  end if;
end point;
