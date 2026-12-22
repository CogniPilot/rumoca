within Rumoca.Worlds.Ocean.Harbor;
function jettySites "Sample runup at each piling and the leading edge of the crosshead"
  output Real points[24,3];
protected
  constant Real boxes[18,7]=jetty();
algorithm
  for i in 1:16 loop
    points[i,:]:={boxes[i+2,1],boxes[i+2,2]-boxes[i+2,5],boxes[1,3]-boxes[1,6]-.17};
  end for;
  for i in 1:8 loop
    points[16+i,:]:={boxes[2,1]+((i-.5)/4-1)*boxes[2,4],boxes[2,2]-boxes[2,5],boxes[2,3]-boxes[2,6]};
  end for;
end jettySites;
