// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Environment;
function packedElevation "Periodic elevation in a row-major tile embedded in a field provider"
  input Real data[:];
  input Integer offset(min=0) "Number of values before the tile";
  input Integer rows(min=1),cols(min=1);
  input Real east,north,period;
  output Real elevation;
protected
  Integer i,j,ii,jj,row,nextRow;
  Real a,b;
algorithm
  (i,ii,a):=periodicAxis(east,cols,period);
  (j,jj,b):=periodicAxis(north,rows,period);
  row:=offset+(j-1)*cols;
  nextRow:=offset+(jj-1)*cols;
  elevation:=(1-b)*((1-a)*data[row+i]+a*data[row+ii])
    +b*((1-a)*data[nextRow+i]+a*data[nextRow+ii]);
end packedElevation;
