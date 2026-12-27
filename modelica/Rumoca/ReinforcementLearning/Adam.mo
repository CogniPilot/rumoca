// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.

within Rumoca.ReinforcementLearning;
package Adam "Coordinate operators for adaptive moment estimation"
  function corrections "Bias correction denominators after a one-based update"
    input Integer step(min=1);
    input Real beta1;
    input Real beta2;
    output Real correction[2];
  algorithm
    correction := {1-beta1^step,1-beta2^step};
  end corrections;

  function advance "New parameter, first moment and second moment"
    input Real value;
    input Real gradient;
    input Real first;
    input Real second;
    input Real rate;
    input Real beta1;
    input Real beta2;
    input Real epsilon;
    input Real correction[2];
    output Real updated[3];
  protected
    Real m;
    Real v;
  algorithm
    m := beta1*first + (1-beta1)*gradient;
    v := beta2*second + (1-beta2)*gradient^2;
    updated := {value - rate*(m/correction[1])/(sqrt(v/correction[2])+epsilon),m,v};
  end advance;

  annotation(Documentation(info="<html><p>Compute the corrections once per step and use
the same values for every parameter. Both decay rates must lie in [0,1),
and epsilon must be positive. See Kingma and Ba, <a href=\"https://arxiv.org/abs/1412.6980\">
Adam, A Method for Stochastic Optimization</a> (ICLR 2015).</p></html>"));
end Adam;
