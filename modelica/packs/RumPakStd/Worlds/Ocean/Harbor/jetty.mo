within RumPakStd.Worlds.Ocean.Harbor;
function jetty "South beach landing, guided float, piles and gangway in ENU"
  input Real deck=.84;
  input Real piles[8,7]=jettyPiles();
  output Real boxes[18,7];
protected
  Real f;
algorithm
  boxes[1,:]:={40,27.53,.75,1,2.07,.09,0};
  boxes[2,:]:={40,18.65,deck-.38,3.35,1.05,.38,0};
  boxes[3:10,:]:=piles;
  for i in 1:8 loop
    f:=(i-.5)/8;
    boxes[10+i,:]:={40,25.46-gangwayReach(deck)*f,.75+f*(deck-.84),1,gangwayReach(deck)/16,.09+abs(deck-.84)/16,0};
  end for;
end jetty;
