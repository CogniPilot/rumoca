within RumPakStd.Worlds.Ocean.Harbor;
function jettySites "Relative entry probes at guide piles, gangway and boarding edge"
  input Real deck=.84;
  input Real boxes[18,7]=jetty(deck);
  output Real points[24,3];
algorithm
  for i in 1:8 loop
    points[i,:]:={boxes[i+2,1],boxes[i+2,2]-.095,.49};
    points[i+8,:]:={40+(if mod(i,2)==0 then 1 else -1),boxes[10+i,2],boxes[10+i,3]-.09};
    points[i+16,:]:={40+((i-.5)/4-1)*3.35,17.6,deck-.18};
  end for;
end jettySites;
