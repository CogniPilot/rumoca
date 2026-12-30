within Rumoca.Rendering;
model ValueNoise "Bicubic ease between four seeded lattice values"
  input Real x,y,phaseX,phaseY,gain;
  output Real amplitude;
protected
  Real i,j,u,v,a,b,c,d,fx,fy;
equation
  i=noEvent(floor(x));
  j=noEvent(floor(y));
  fx=x-i;
  fy=y-j;
  u=fx*fx*(3-2*fx);
  v=fy*fy*(3-2*fy);
  a=gain*sin(phaseX*i+phaseY*j);
  b=gain*sin(phaseX*(i+1)+phaseY*j);
  c=gain*sin(phaseX*i+phaseY*(j+1));
  d=gain*sin(phaseX*(i+1)+phaseY*(j+1));
  amplitude=(1-v)*((1-u)*(a-noEvent(floor(a)))+u*(b-noEvent(floor(b))))+
    v*((1-u)*(c-noEvent(floor(c)))+u*(d-noEvent(floor(d))));
end ValueNoise;
