// SPDX-License-Identifier: Apache-2.0
within Rumoca.Compute.Identification;
function chain "Vary dependent arithmetic at fixed input and output traffic"
  input Real startValue;
  input Real scale;
  input Real offset;
  input Real iterations;
  output Real value;
algorithm
  value := startValue;
  for k in 1:128 loop
    if k > iterations then
      break;
    end if;
    value := scale * value + offset;
  end for;
end chain;
