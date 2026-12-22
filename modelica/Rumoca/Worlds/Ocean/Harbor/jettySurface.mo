within Rumoca.Worlds.Ocean.Harbor;
function jettySurface "Local runup and scattering of the incident sea at the harbor jetty"
  import Rumoca.Marine.Sailing.Shore.smoothStep;
  input Real x,y,z "Incident surface point, ENU [m]";
  input Real tide,bearing,seaTime;
  output Real height;
protected
  constant Real boxes[18,7]=jetty();
  constant Real soffit=boxes[1,3]-boxes[1,6];
  constant Real deck=boxes[1,3]+boxes[1,6];
  Real span,d2,r,dx,dy,facing,incident,response,impact,ridge;
algorithm
  height:=z;
  span:=min(max(abs(x-boxes[i,1])-boxes[i,4],abs(y-boxes[i,2])-boxes[i,5]) for i in 1:2);
  if span>1.35 then return; end if;
  // Only the nearest pile contributes. Short ripples travel out from its upstream face.
  dx:=x-boxes[3,1];
  dy:=y-boxes[3,2];
  for i in 4:18 loop
    d2:=(x-boxes[i,1])^2+(y-boxes[i,2])^2;
    if d2<dx^2+dy^2 then
      dx:=x-boxes[i,1];
      dy:=y-boxes[i,2];
    end if;
  end for;
  r:=sqrt(dx^2+dy^2);
  facing:=(dx*cos(bearing)+dy*sin(bearing))/max(r,.01);
  incident:=min(.32,max(-.25,z-tide));
  response:=(1-smoothStep((r-.09)/1.01))*(.5-.48*facing);
  height:=z+response*(.38*incident+.11*abs(incident)*sin(14*r-11.7*seaTime));
  // The edge redirects incident water until the span is submerged. A
  // flooded deck transmits the crest continuously across its full width.
  impact:=smoothStep((height-soffit+.10)/.23)*(1-smoothStep((height-deck)/.50));
  ridge:=.105*impact*exp(-7*abs(span-.12));
  height:=height+ridge*smoothStep(span/.12);
end jettySurface;
