// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package Trajectory "Interpolation of saved states and trajectory objective terms"
  import F = Rumoca.DifferentialEquations.FixedStep;
  import T = Rumoca.LinearAlgebra.Transformations;

  function basisFactor "One factor of the Lagrange basis on distinct nodes"
    input Real at;
    input Real node;
    input Real other;
    output Real factor;
  algorithm
    factor := (at-other)/(node-other);
  end basisFactor;

  function history "Interpolate offsets on a strictly increasing history without crossing jumps"
    input Real times[:];
    input Real values[size(times,1)];
    input Real at;
    input Real base "Value at the lower end of the bracketing interval";
    output Real value;
    output Boolean valid;
  protected
    Real weight;
    Real offset;
  algorithm
    offset := 0;
    valid := size(times,1) >= 3;
    for i in 1:size(times,1) loop
      if not T.finite(values[i]) then
        valid := false;
        break;
      end if;
      weight := 1;
      for j in 1:size(times,1) loop
        if j <> i then
          weight := weight*basisFactor(at,times[i],times[j]);
        end if;
      end for;
      offset := T.accumulate(offset,weight,values[i]-base);
    end for;
    value := base+offset;
    valid := valid and T.finite(value);
  end history;

  function nodeFraction "Zero-based position on the unit checkpoint interval"
    input Real index;
    input Real degree;
    output Real position;
  algorithm
    position := index/degree;
  end nodeFraction;

  function checkpointWeight "Reconstruct an accepted step on its equispaced nodes"
    input Integer index;
    input Integer degree;
    input Real theta;
    output Real weight;
  protected
    Real node = nodeFraction(index,degree);
  algorithm
    weight := 1;
    for j in 0:degree loop
      if j <> index then
        weight := weight*basisFactor(theta,node,nodeFraction(j,degree));
      end if;
    end for;
  end checkpointWeight;

  function linear "Piecewise linear data or history over a strictly increasing interval"
    input Real firstTime;
    input Real lastTime;
    input Real first;
    input Real last;
    input Real at;
    output Real value;
  protected
    Real weight = F.fraction(firstTime,lastTime,at);
  algorithm
    value := T.accumulate(first,weight,last-first);
  end linear;

  function term "A weighted state or squared tracking error and its state derivative"
    input Real weight;
    input Real value;
    input Real target;
    input Boolean squared;
    output Real cost;
    output Real gradient;
  protected
    Real deviation;
  algorithm
    if squared then
      deviation := value-target;
      cost := weight*deviation*deviation;
      gradient := 2*weight*deviation;
    else
      cost := weight*value;
      gradient := weight;
    end if;
  end term;

  function reverseTime "Stay inside the forward domain at the reverse integration endpoints"
    input Real first;
    input Real last;
    input Real tau;
    output Real t;
  algorithm
    t := min(last,max(first,last-tau));
  end reverseTime;
  annotation(Documentation(info="<html>
<p>Supply saved times in strictly increasing order.
<a href=\"modelica://Rumoca.DifferentialEquations.Trajectory.linear\">linear</a>
interpolates between adjacent samples, while
<a href=\"modelica://Rumoca.DifferentialEquations.Trajectory.history\">history</a>
reconstructs an offset from a supplied base. Check the validity flag before using a
reconstructed value. Keep intervals on the same side of a discontinuity.</p>
</html>"));
end Trajectory;
