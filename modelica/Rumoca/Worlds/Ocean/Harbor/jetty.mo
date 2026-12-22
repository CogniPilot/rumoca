within Rumoca.Worlds.Ocean.Harbor;
function jetty "South beach deck, crosshead and piles in EarthWorld box format"
  output Real boxes[18,7];
protected
  Real x,y,top,base;
  Integer k;
algorithm
  boxes[1,:]:={40,24.65,.75,1,4.95,.09,0};
  boxes[2,:]:={40,18.65,.75,3.35,1.05,.09,0};
  for side in 1:2 loop
    for i in 1:8 loop
      k:=2+8*(side-1)+i;
      x:=40+(2*side-3)*(if i<=6 then .96 else 3.17);
      y:=if i<=6 then 19.85+1.87*(i-1) else 17.75+1.8*(i-7);
      top:=if i<=6 then 1.64 else 1.36;
      base:=Rumoca.Marine.Sailing.Shore.seabed(x,y)-.35;
      boxes[k,:]:={x,y,(top+base)/2,.095,.095,(top-base)/2,0};
    end for;
  end for;
end jetty;
