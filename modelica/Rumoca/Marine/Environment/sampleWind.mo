within Rumoca.Marine.Environment;
function sampleWind "Bilinear sample of the horizontal wind on a periodic square tile"
  input Real grid[:,:,3];
  input Real east,north,period;
  output Real wind[3];
protected
  Real x,y,a,b;
  Integer i,j,k,l;
  Integer n;
algorithm
  n:=size(grid,1);
  assert(n>0 and n==size(grid,2) and period>0,"Invalid wind tile dimensions or period");
  x:=mod(east,period)*n/period;y:=mod(north,period)*n/period;
  i:=min(n,integer(floor(x))+1);j:=min(n,integer(floor(y))+1);
  k:=mod(i,n)+1;l:=mod(j,n)+1;a:=x-i+1;b:=y-j+1;
  for axis in 1:2 loop
    wind[axis]:=windCellValue(grid[j,i,axis],grid[j,k,axis],grid[l,i,axis],grid[l,k,axis],a,b);
  end for;
  wind[3]:=0;
end sampleWind;
