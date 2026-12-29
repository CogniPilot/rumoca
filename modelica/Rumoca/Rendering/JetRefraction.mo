within Rumoca.Rendering;
model JetRefraction "Screen displacement through a turbulent jet, in the nozzle's unit box"
  input Real eyeX,eyeY,eyeZ,x,y,z;
  input Real pixelX,pixelY,age(unit="s"),power;
  output Real shiftX,shiftY,coverage;
protected
  Real dx,dy,dz,closest,downstream,radius,radial,startFade,endFade,s,t;
equation
  dx=x-eyeX;
  dy=y-eyeY;
  dz=z-eyeZ;
  closest=max(0,-(eyeY*dy+eyeZ*dz)/max(1e-8,dy^2+dz^2));
  downstream=min(1,max(0,0.5-eyeX-closest*dx));
  radius=sqrt((eyeY+closest*dy)^2+(eyeZ+closest*dz)^2);
  radial=min(1,max(0,(radius-0.03)/(0.15+0.30*downstream)));
  startFade=min(1,downstream/0.09);
  endFade=min(1,(1-downstream)/0.6);
  coverage=(1-radial^2*(3-2*radial))*startFade^2*(3-2*startFade)*endFade^2*(3-2*endFade);
  s=0.058*pixelX+15*downstream-12*age;
  t=0.058*pixelY-4*age;
  shiftX=power*coverage*(1.6*sin(s+cos(t))+0.64*sin(2.4*t+3*age));
  shiftY=power*coverage*(3.2*cos(t+sin(s))+1.68*cos(2.4*s+3*age));
end JetRefraction;
