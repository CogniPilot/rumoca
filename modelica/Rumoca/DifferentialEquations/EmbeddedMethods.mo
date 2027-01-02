// SPDX-License-Identifier: Apache-2.0
within Rumoca.DifferentialEquations;
package EmbeddedMethods "Explicit embedded pairs with the last stage at the accepted state"
  constant Real safety = 0.9;
  constant Real minimumFactor = 0.2;
  constant Real maximumFactor = 5;

  constant Integer dpOrder = 5;
  constant Real dpC[7] = {0,1/5,3/10,4/5,8/9,1,1};
  constant Real dpA[7,7] = {
    {0,0,0,0,0,0,0},
    {1/5,0,0,0,0,0,0},
    {3/40,9/40,0,0,0,0,0},
    {44/45,-56/15,32/9,0,0,0,0},
    {19372/6561,-25360/2187,64448/6561,-212/729,0,0,0},
    {9017/3168,-355/33,46732/5247,49/176,-5103/18656,0,0},
    {35/384,0,500/1113,125/192,-2187/6784,11/84,0}};
  constant Real dpLow[7] = {5179/57600,0,7571/16695,393/640,-92097/339200,187/2100,1/40};

  constant Integer bsOrder = 3;
  constant Real bsC[4] = {0,1/2,3/4,1};
  constant Real bsA[4,4] = {{0,0,0,0},{1/2,0,0,0},{0,3/4,0,0},{2/9,1/3,4/9,0}};
  constant Real bsLow[4] = {7/24,1/4,1/3,1/8};

  record Pair "The last row of A is the high-order blend, b gives the embedded estimate"
    Integer order(min=2);
    Boolean primary "Use this pair if no adaptive method is requested";
    Integer stages(min=2);
    Real c[stages];
    Real A[stages,stages];
    Real b[stages];
    Real exponent = -1.0/order;
    Real safetyFactor = safety;
    Real minFactor = minimumFactor;
    Real maxFactor = maximumFactor;
    Real defaultTolerance = 1.0e-6;
    Integer maxSubsteps = 100000;
  end Pair;

  model Catalogue "Adaptive Co-Simulation methods exported with their step controllers"
    final parameter Pair DormandPrince54(order=dpOrder,primary=true,
      stages=size(dpC,1),c=dpC,A=dpA,b=dpLow);
    final parameter Pair BogackiShampine32(order=bsOrder,primary=false,
      stages=size(bsC,1),c=bsC,A=bsA,b=bsLow);
  end Catalogue;

  function firstStep "Use a previous suggestion only within the communication interval"
    input Real hint;
    input Real span;
    output Real h;
  algorithm
    h := if hint > 0 then min(hint,span) else span;
  end firstStep;

  function errorScale "Share one error scale between the endpoint and the initial jump"
    input Real start;
    input Real high;
    input Real atol;
    input Real rtol;
    output Real scale;
  algorithm
    scale := max(atol+rtol*max(abs(start),abs(high)),2.2250738585072014e-308);
  end errorScale;

  function errorRatio "Scale the difference of the two rounded endpoints"
    input Real high;
    input Real low;
    input Real scale;
    output Real ratio;
  algorithm
    ratio := abs(high-low)/scale;
  end errorRatio;

  function updateError "Accumulate the infinity norm or report a failed local estimate"
    input Real previous;
    input Real start;
    input Real high;
    input Real low;
    input Real tol;
    output Real updated;
  protected
    Real ratio = errorRatio(high,low,errorScale(start,high,tol,tol));
  algorithm
    updated := if Rumoca.LinearAlgebra.Transformations.finite(ratio)
      then max(previous,ratio) else ratio;
  end updateError;

  function accepted "The largest normalized local error fits the requested tolerance"
    input Real errorNorm;
    output Boolean ok;
  algorithm
    ok := errorNorm <= 1;
  end accepted;

  function stepFactor "Bound growth and shrinkage for a supplied embedded pair"
    input Real errorNorm(min=0);
    input Real exponent;
    input Real safetyFactor;
    input Real lower;
    input Real upper;
    output Real factor;
  protected
    // A negative exponent needs a positive base even on targets that
    // evaluate both operands of a conditional select.
    Real base = if errorNorm > 0 then errorNorm else 1.0;
  algorithm
    factor := if errorNorm > 0 then min(upper,max(lower,safetyFactor*base^exponent))
      else upper;
  end stepFactor;
  annotation(Documentation(info="<html>
<p>An embedded pair estimates local error from two endpoints computed with shared stages.
Divide the absolute difference by a positive scale for each coordinate and take the
largest ratio.
<a href=\"modelica://Rumoca.DifferentialEquations.EmbeddedMethods.accepted\">accepted</a>
accepts a normalized error of exactly 1. This test concerns one step.</p>
</html>"));
end EmbeddedMethods;
