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

  function lookAhead "Bias corrected Nesterov direction for a first moment"
    input Real m;
    input Real g;
    input Real beta;
    input Real correctionsPair[2] "Bias correction at this and the following step";
    output Real direction[2] "New moment and extrapolated direction";
  algorithm
    direction[1] := beta*m+(1-beta)*g;
    direction[2] := beta*(direction[1]/correctionsPair[2])+(1-beta)*(g/correctionsPair[1]);
  end lookAhead;

  function nesterov "Nesterov Adam update of a scalar parameter"
    input Real coordinate[4] "Parameter, clipped gradient and two moments";
    input Real hyper[4] "Step size, first and second decay rates and epsilon";
    input Real correction[3] "Two current correction denominators and next first correction";
    output Real updated[3];
  protected
    Real m[2], v;
  algorithm
    m := lookAhead(coordinate[3],coordinate[2],hyper[2],{correction[1],correction[3]});
    v := hyper[3]*coordinate[4]+(1-hyper[3])*coordinate[2]^2;
    updated := {coordinate[1]-hyper[1]*m[2]/(sqrt(v/correction[2])+hyper[4]),m[1],v};
  end nesterov;

  annotation(Documentation(info="<html><p>Compute the corrections once per step and use
the same values for every parameter. Both decay rates must lie in [0,1),
and epsilon must be positive. See Kingma and Ba, <a href=\"https://arxiv.org/abs/1412.6980\">
Adam, A Method for Stochastic Optimization</a> (ICLR 2015).</p></html>"));
end Adam;
