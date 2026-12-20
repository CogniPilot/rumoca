// SPDX-License-Identifier: Apache-2.0
within Rumoca.ReinforcementLearning;
package Random "Reproducible draws for policy training"
  function uniform "One Park–Miller draw using arithmetic within a signed 32-bit integer"
    input Integer seed "State in 1:2147483646";
    output Integer nextSeed;
    output Real value "Strictly between zero and one";
  protected
    Integer candidate;
  algorithm
    candidate := 16807*mod(seed,127773)-2836*div(seed,127773);
    nextSeed := if candidate > 0 then candidate else candidate+2147483647;
    value := nextSeed/2147483647.0;
  end uniform;

  function normal "Draw one standard Gaussian with the Box–Muller transform"
    input Integer seed;
    output Real value;
    output Integer nextSeed;
  protected
    Integer first;
    Real radial;
    Real angle;
  algorithm
    (first,radial) := uniform(seed);
    (nextSeed,angle) := uniform(first);
    value := sqrt(-2*log(radial))*cos(2*3.141592653589793*angle);
  end normal;
end Random;
