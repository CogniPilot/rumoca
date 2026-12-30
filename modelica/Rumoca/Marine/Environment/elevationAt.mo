within Rumoca.Marine.Environment;
function elevationAt "Periodic bilinear elevation on an east-north grid"
  input Real grid[:,:],east,north,period;
  output Real elevation;
protected
  Integer i,j,ii,jj;
  Real a,b;
algorithm
  (i,ii,a):=periodicAxis(east,size(grid,2),period);
  (j,jj,b):=periodicAxis(north,size(grid,1),period);
  elevation:=(1-b)*((1-a)*grid[j,i]+a*grid[j,ii])+b*((1-a)*grid[jj,i]+a*grid[jj,ii]);
end elevationAt;
