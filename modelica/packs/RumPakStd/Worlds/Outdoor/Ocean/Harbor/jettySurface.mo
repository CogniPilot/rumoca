within RumPakStd.Worlds.Outdoor.Ocean.Harbor;
function jettySurface "Local runup and scattering of the incident sea at the harbor jetty"
  import Rumoca.Marine.Sailing.Shore.smoothStep;
  input Real x,y,z "Incident surface point, ENU [m]";
  input Real tide,bearing,seaTime;
  input Real floatLevel=.84;
  output Real height;
protected
  constant Real boxes[18,7]=jetty();
  Real soffit,deck;
  Real span,d2,r,dx,dy,facing,incident,response,impact,ridge;
algorithm
  height:=tide+exposure(x,y)*(z-tide);
  span:=min(max(abs(x-40)-1,abs(y-24.65)-4.95),max(abs(x-40)-3.35,abs(y-18.65)-1.05));
  deck:=if y<=19.7 and abs(x-40)>1 then floatLevel else
    .84+(floatLevel-.84)*min(1,max(0,(25.46-y)/gangwayReach(floatLevel)));
  soffit:=deck-.18;
  if span>1.35 then return; end if;
  // Only the nearest pile contributes. Short ripples travel out from its upstream face.
  dx:=x-boxes[3,1];
  dy:=y-boxes[3,2];
  for i in 4:10 loop
    d2:=(x-boxes[i,1])^2+(y-boxes[i,2])^2;
    if d2<dx^2+dy^2 then
      dx:=x-boxes[i,1];
      dy:=y-boxes[i,2];
    end if;
  end for;
  r:=sqrt(dx^2+dy^2);
  facing:=(dx*cos(bearing)+dy*sin(bearing))/max(r,.01);
  incident:=min(.32,max(-.25,height-tide));
  response:=(1-smoothStep((r-.09)/1.01))*(.5-.48*facing);
  height:=height+response*(.38*incident+.11*abs(incident)*sin(14*r-11.7*seaTime));
  // The edge redirects incident water until the span is submerged. A
  // flooded deck transmits the crest continuously across its full width.
  impact:=smoothStep((height-soffit+.10)/.23)*(1-smoothStep((height-deck)/.50));
  ridge:=.105*impact*exp(-7*abs(span-.12));
  height:=height+ridge*smoothStep(span/.12);
end jettySurface;
