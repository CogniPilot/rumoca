within Rumoca.Rendering;
model WaterDroplet "Short lived ballistic drops swept aft from a breaking bow"
  input Real startF,startL,launchF,launchL,launchZ,flux,forward,lateral,clock_s,seed;
  output Real localF,localL,lift,radius_m,visibility;
protected
  Real a,b,c,m,n,p,cycle,rise,life,t,height,active,density;
equation
  a=seed*.754877666;
  b=seed*.569840291;
  c=seed*.438579;
  m=a-noEvent(floor(a));
  n=b-noEvent(floor(b));
  p=c-noEvent(floor(c));
  cycle=clock_s*(1.7+1.25*p)+m;
  life=cycle-noEvent(floor(cycle));
  rise=launchZ*(.56+1.10*n);
  t=life/(1.7+1.25*p);
  height=.008+t*(rise-4.903325*t);
  active=min(1,max(0,180*height))*min(1,(1-life)*9);
  density=min(1,max(0,flux*8500));
  localF=startF+(launchF-forward*(.74+.70*p))*t-.22*m;
  localL=startL+(launchL*(.52+1.08*p)-lateral)*t;
  lift=max(0,height);
  radius_m=(.012+.047*m*m+.015*life)*(.75+.25*density);
  visibility=active*density*(.94-.41*m);
end WaterDroplet;
