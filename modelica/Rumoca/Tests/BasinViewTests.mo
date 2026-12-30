within Rumoca.Tests;
model BasinViewTests "Wake displacement and the waterline in the model basin"
  import Rumoca.Rendering.BasinView;
  BasinView.BasinStencil left(east=-5.5,north=0,originE=-5.5,originN=0,period=12.8);
  BasinView.BasinStencil right(east=34.5,north=0,originE=0,originN=0,period=12.8);
  BasinView.BasinPoint point(east=0,north=0,
    a0=1,a1=254/255,a2=0,a3=0,b0=0,b1=0,b2=0,b3=0,
    c0=1,c1=254/255,c2=0,c3=0,d0=0,d1=0,d2=0,d3=0,
    weightE=.25,weightN=.1,scaleA=.08,scaleB=.08,blend=.25,gain=.75,
    firstHi=127/255,firstLo=1,lastHi=1,lastLo=254/255,
    amplitude=.02,ke=1,kn=0,omega=1,phase=0,clock_s=0);
  model Reflection
    extends BasinView.BasinMirror(ax=1,ay=0,az=0,bx=0,by=0,bz=-1,x=2,y=0,z=4,eyeX=2,eyeZ=4,
      xx=1,yx=0,wx=-1,xz=0,yz=-1,wz=1,x0=-1,y0=3);
  end Reflection;
  Reflection hall(eyeY=2,w0=2,contours=0),submerged(eyeY=-2,w0=2,contours=0),
    horizon(eyeY=2,w0=-2,contours=0),chart(eyeY=2,w0=2,contours=1);
  BasinView.BasinWater deck(hallR=1,hallG=1,hallB=1,fresnel=0,front=1,contours=0,
    wake=point.wake,pixel=.001,inside=1,deck=.5,scale=.3,water=point.elevation);
equation
  assert(abs(left.stationU*641-.5)+abs(right.stationU*641-640.5)<1e-8 and
    left.gain>.999 and right.gain<.001,"The full wave train spans the basin beyond the moving wake");
  assert(abs(point.wake-.0075)<1e-9 and abs(point.elevation-.1525)<1e-9,
    "Contours carry only the wake component of the displaced surface");
  assert(abs(hall.u-.625)+abs(hall.v-.375)+abs(hall.fresnel-.0204)<1e-8,
    "The hall reflection uses the still-water plane and the surface normal");
  assert(submerged.fresnel+horizon.fresnel+chart.fresnel<1e-9,
    "An unavailable reflection cannot contribute light");
  assert(deck.opacity<1e-9,"The ship deck masks the spectral surface");
end BasinViewTests;
