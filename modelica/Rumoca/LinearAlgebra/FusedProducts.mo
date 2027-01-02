// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Adapted from NablaEngine g1_engine/step.py and source.py, Copyright 2026 The NablaEngine Authors.
// https://github.com/sailab-ai/NablaEngine/blob/ac6f419878f4da47dfe6859a8316b5a409fbd656/src/nablaengine/g1_engine/step.py
within Rumoca.LinearAlgebra;
package FusedProducts "Vector products and reductions with a defined fused rounding order"
  import fma = Rumoca.MathUtilities.fusedMultiplyAdd;

  function vectorProduct "Round the second product before subtraction"
    input Real a[3], b[3];
    output Real c[3];
  algorithm
    c := {fma(a[2],b[3],-(a[3]*b[2])),fma(a[3],b[1],-(a[1]*b[3])),
      fma(a[1],b[2],-(a[2]*b[1]))};
  end vectorProduct;

  function dot3 "Inner product with one rounded product"
    input Real a[3], b[3];
    output Real result;
  algorithm
    result := fma(a[3],b[3],fma(a[1],b[1],a[2]*b[2]));
  end dot3;

  function dot4 "Four-component inner product with a fixed accumulation order"
    input Real a[4], b[4];
    output Real value;
  algorithm
    value := fma(a[4],b[4],dot3(a[1:3],b[1:3]));
    annotation(Documentation(info="<html>
<p>The second pair supplies the initial product. The function adds the first and third
products through <a href=\"modelica://Rumoca.LinearAlgebra.FusedProducts.dot3\">dot3</a>
and then the fourth with
<a href=\"modelica://Rumoca.MathUtilities.fusedMultiplyAdd\">fusedMultiplyAdd</a>. With
{1,2,3,4} and {1,0,-1,2} the inner product is 6.</p>
</html>"));
  end dot4;

  function combine "Addition and subtraction of one pair"
    input Real x[2];
    output Real y[2];
  algorithm
    y := {x[1]+x[2],x[1]-x[2]};
  end combine;

  function scale "One rounded product"
    input Real x[2];
    output Real y[1];
  algorithm
    y[1] := x[1]*x[2];
  end scale;

  function accumulate "Add or subtract a product with one rounding"
    input Real x[3];
    output Real y[2];
  algorithm
    y := {fma(x[1],x[2],x[3]),fma(-x[1],x[2],x[3])};
  end accumulate;

  function transposeTerm "Three-term inner product of two concatenated vectors"
    input Real x[6];
    output Real y[1];
  algorithm
    y[1] := dot3(x[1:3],x[4:6]);
  end transposeTerm;

  function rankUpdate "Accumulate the three terms of a rank update in ascending order"
    input Real x[7];
    output Real y[1];
  algorithm
    y[1] := fma(x[3],x[6],fma(x[2],x[5],fma(x[1],x[4],x[7])));
  end rankUpdate;

  function reducePartials "Balanced sum matching the five reduction rounds of the split forward"
    input Real partials[32];
    output Real total;
  protected
    Real sums[32];
    Integer stride;
  algorithm
    sums := partials;
    stride := 16;
    for level in 1:5 loop
      for k in 1:16 loop
        if k > stride then
          break;
        end if;
        sums[k] := sums[k]+sums[k+stride];
      end for;
      stride := div(stride,2);
    end for;
    total := sums[1];
  end reducePartials;

  function innerProduct "Partition the terms by index before pairwise reduction"
    input Real a[:], b[size(a,1)];
    output Real result;
  protected
    Real sums[32];
    Integer k;
  algorithm
    sums := zeros(32);
    for j in 1:size(a,1) loop
      k := 1+mod(j-1,32);
      sums[k] := fma(a[j],b[j],sums[k]);
    end for;
    result := reducePartials(sums);
  end innerProduct;

  function rowProduct "Odd and even products of one row in ascending column order"
    input Real M[:,:], v[size(M,2)];
    input Integer i;
    output Real total;
  protected
    Real a, b;
  algorithm
    a := 0;
    b := 0;
    for j in 1:2:size(M,2)-1 loop
      a := fma(M[i,j],v[j],a);
      b := fma(M[i,j+1],v[j+1],b);
    end for;
    if mod(size(M,2),2) == 1 then
      a := fma(M[i,size(M,2)],v[size(M,2)],a);
    end if;
    total := a+b;
  end rowProduct;

  function matvec "Each row has an independent reduction"
    input Real M[:,:], v[size(M,2)];
    output Real result[size(M,1)];
  algorithm
    result := {rowProduct(M,v,i) for i in 1:size(M,1)};
  end matvec;
  annotation(Documentation(info="<html>
<p>For a dot product with a specified order, use
<a href=\"modelica://Rumoca.LinearAlgebra.FusedProducts.dot3\">dot3</a> or
<a href=\"modelica://Rumoca.LinearAlgebra.FusedProducts.dot4\">dot4</a>. Both start with
the second pair of components. Keep that order when comparing near-cancelling products
because rounding can change the result.</p>
</html>"));
end FusedProducts;
