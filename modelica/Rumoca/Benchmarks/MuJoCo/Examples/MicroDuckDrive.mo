// SPDX-License-Identifier: Apache-2.0
within Rumoca.Benchmarks.MuJoCo.Examples;
package MicroDuckDrive "Joint commands used by the MicroDuck comparison"
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function command "Convert the replay action into generalized force and damping"
    input Real action[15];
    input Real home[15];
    input Real lower[15];
    input Real upper[15];
    input Real position[22];
    input Real velocity[21];
    input Real nominalDamping;
    input Real stopDamping;
    output Real applied[21];
    output Real damping[21];
  protected
    Integer index;
    Real target;
    Real q;
    Real v;
    Real torque;
    Real friction;
    Real stop;
  algorithm
    applied := zeros(21);
    damping := zeros(21);
    for joint in 1:15 loop
      index := MicroDuckLayout.velocityStart[joint + 1];
      q := position[MicroDuckLayout.positionStart[joint + 1]];
      v := velocity[index];
      target := fusedMultiplyAdd(0.5*(upper[joint] - lower[joint]),
        min(max(action[joint], -1), 1), home[joint]);
      target := min(max(target, lower[joint]), upper[joint]);
      torque := min(max(0.55*(target - q), -0.96), 0.96);
      friction := if joint == 10 then 0 else 0.0048*tanh(v/0.005);
      stop := 0;
      if q > upper[joint] then
        stop := -max(0, fusedMultiplyAdd(v, stopDamping, 100*(q - upper[joint])));
      elseif q < lower[joint] then
        stop := max(0, fusedMultiplyAdd(lower[joint] - q, 100, -stopDamping*v));
      end if;
      damping[index] := if stop <> 0 then nominalDamping + stopDamping else nominalDamping;
      applied[index] := fusedMultiplyAdd(damping[index] - nominalDamping, v, torque - friction + stop);
    end for;
  end command;

  annotation(Documentation(info = "<html>
<p>The benchmark drives each hinge toward a bounded target with torque
saturation, smooth friction on the servos, and a spring-damper travel
stop. The jaw has no smooth friction. Joint damping is split out for
Warp's implicit Euler damping correction. The applied force includes the
corresponding adjustment when a stop is loaded.</p>
</html>"));
end MicroDuckDrive;
