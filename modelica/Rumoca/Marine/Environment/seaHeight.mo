within Rumoca.Marine.Environment;
function seaHeight "Sample the 64 m periodic harbor grid"
  input Real tile[32,32],x,y;
  output Real h;
algorithm
  h:=elevationAt(tile,x,y,64);
end seaHeight;
