// SPDX-License-Identifier: Apache-2.0
within ;
package HeatBench "Semidiscrete heat equation on a unit interval with zero end temperatures"
  constant Real diffusivity = 0.1;

  function row "Three-point stencil at one of n interior nodes"
    input Real n;
    input Real left;
    input Real center;
    input Real right;
    output Real rate;
  algorithm
    rate := diffusivity*(n+1)^2*(left-2*center+right);
  end row;

  function solution "Slowest and fastest eigenmodes of the discrete operator"
    input Real n;
    input Real i "One-based interior node";
    input Real t;
    output Real temperature;
  protected
    Real theta = acos(-1.0)/(n+1);
    Real scale = -4*diffusivity*(n+1)^2*t;
  algorithm
    temperature := sin(i*theta)*exp(scale*sin(theta/2)^2)
      + 0.1*sin(i*n*theta)*exp(scale*sin(n*theta/2)^2);
  end solution;
end HeatBench;
