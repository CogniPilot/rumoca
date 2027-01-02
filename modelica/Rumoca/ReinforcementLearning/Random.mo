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
    annotation(Documentation(info="<html>
<p>The outputs are the next seed followed by a value strictly between 0 and 1. Starting from 1
gives seed 16807 and value 16807/2147483647. Keep the returned integer for the following
call.</p>
</html>"));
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
    annotation(Documentation(info="<html>
<p>Each standard normal sample consumes two uniform draws. The sample comes first and the
updated integer seed second. Starting with seed 1 leaves seed 282475249 after one call.</p>
</html>"));
  end normal;
  annotation(Documentation(info="<html>
<p>Choose an initial integer from 1 through 2147483646 and pass the returned seed to the next
draw. Replaying the same sequence of calls reproduces the input states. Check the result order
because the uniform and normal functions return the seed in different positions.</p>
</html>"));
end Random;
