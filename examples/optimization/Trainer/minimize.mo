// SPDX-License-Identifier: Apache-2.0
within Trainer;
function minimize "Cruise sizing objective with its reverse-mode gradient"
  extends Rumoca.Optimization.boxMinimize(redeclare function evaluate=criterion);
  function criterion
    input Real x[:],context[:];
    output Real f,g[size(x,1)];
  algorithm
    (f,g):=mission(x,context[1]);
  end criterion;
end minimize;
