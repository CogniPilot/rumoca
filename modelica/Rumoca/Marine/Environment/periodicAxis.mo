// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Environment;
function periodicAxis "Indices and interpolation fraction along a periodic grid"
  input Real coordinate;
  input Integer count(min=1);
  input Real period;
  output Integer first;
  output Integer second;
  output Real fraction;
protected
  Real x;
algorithm
  x:=coordinate*count/period;
  first:=1+mod(integer(floor(x)),count);
  second:=1+mod(first,count);
  fraction:=x-floor(x);
end periodicAxis;
