within RumPakStd.Worlds.Outdoor.Ocean.Harbor;
function jetty "South beach landing, guided float, piles and gangway in ENU"
  input Real deck=.84;
  output Real boxes[18,7];
protected
  Real x,y,top,base,f;
  Integer k;
algorithm
  boxes[1,:]:={40,27.53,.75,1,2.07,.09,0};
  boxes[2,:]:={40,18.65,deck-.38,3.35,1.05,.38,0};
  for side in 1:2 loop
    for i in 1:4 loop
      k:=2+4*(side-1)+i;
      x:=40+(2*side-3)*(if i<=2 then .96 else 3.17);
      y:=if i<=2 then 27.33+1.87*(i-1) else 17.75+1.8*(i-3);
      top:=if i<=2 then 1.64 else 4.16;
      base:=Rumoca.Marine.Sailing.Shore.seabed(x,y)-.35;
      boxes[k,:]:={x,y,(top+base)/2,.095,.095,(top-base)/2,0};
    end for;
  end for;
  for i in 1:8 loop
    f:=(i-.5)/8;
    boxes[10+i,:]:={40,25.46-gangwayReach(deck)*f,.75+f*(deck-.84),1,gangwayReach(deck)/16,.09+abs(deck-.84)/16,0};
  end for;
end jetty;
