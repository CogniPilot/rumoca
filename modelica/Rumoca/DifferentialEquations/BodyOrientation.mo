// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package BodyOrientation "Checked updates of a scalar-first body-to-world quaternion"
  import Q = Rumoca.LieGroups.SO3.Quat;
  import T = Rumoca.LinearAlgebra.Transformations;

  function unit "Check the supplied radius before applying a rotation"
    input Real q[4];
    output Boolean valid;
  protected
    Real length;
  algorithm
    length := 0;
    valid := true;
    for i in 1:4 loop
      valid := valid and T.finite(q[i]);
      length := T.extendNorm(length,q[i]);
    end for;
    valid := valid and abs(length-1) <= 1e-10;
  end unit;

  function advance "Compose the updated body angular velocity on the right"
    input Real q[4];
    input Real omega[3] "Body angular velocity after the velocity update";
    input Real h;
    output Real next[4] "Original orientation when rejected";
    output Boolean accepted;
  protected
    Real candidate[4];
  algorithm
    next := q;
    accepted := unit(q) and T.finite(h) and h > 0;
    for i in 1:3 loop
      accepted := accepted and T.finite(omega[i]) and T.finite(h*omega[i]);
    end for;
    if accepted then
      candidate := Q.product(q,Q.exp_map(h*omega));
      accepted := unit(candidate);
      if accepted then
        next := Q.normalize(candidate);
      end if;
    end if;
  end advance;

  function bodyVectorToWorld "Transform a vector expressed in the body frame"
    input Real q[4];
    input Real v[3];
    output Real world[3] "Original vector when rejected";
    output Boolean accepted;
  protected
    Real candidate[3];
  algorithm
    world := v;
    accepted := unit(q);
    for i in 1:3 loop
      accepted := accepted and T.finite(v[i]);
    end for;
    if accepted then
      candidate := Q.rotate(q,v);
      for i in 1:3 loop
        accepted := accepted and T.finite(candidate[i]);
      end for;
      if accepted then
        world := candidate;
      end if;
    end if;
  end bodyVectorToWorld;
  annotation(Documentation(info="<html>
<p>Pass a unit body-to-world quaternion with scalar first.
<a href=\"modelica://Rumoca.DifferentialEquations.BodyOrientation.advance\">advance</a>
takes the updated angular velocity in body axes in rad/s and a positive duration in
seconds. Check <code>accepted</code>. On rejection the returned quaternion is the
original one.</p>
</html>"));
end BodyOrientation;
