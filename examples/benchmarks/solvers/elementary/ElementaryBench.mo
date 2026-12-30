// Adapted from libm 0.2.16 exp.rs and FreeBSD msun e_exp.c.
// Copyright (C) 2004 by Sun Microsystems, Inc. All rights reserved.
// Permission to use, copy, modify, and distribute this
// software is freely granted, provided that this notice
// is preserved.
// The scaled norm follows libm 0.2.16 hypot.rs (MIT license).
within ;
package ElementaryBench "Binary64 elementary kernels for comparison with libm"
  function nearestExponent "Range reduction for the exponential"
    input Real x;
    input Real a;
    output Integer k;
  protected
    Integer magnitude;
  algorithm
    // The lower boundary matches the high-word comparison in libm.
    magnitude := if a >= 0.3465735912322998 then integer(1.4426950408889634*a + 0.5) else 0;
    k := if x < 0 then -magnitude else magnitude;
  end nearestExponent;

  function reducedExp "Approximate exp(x - k log(2)) with a split log(2)"
    input Real x;
    input Integer k;
    output Real y;
  protected
    Real hi, lo, r, z, c, correction;
  algorithm
    hi := x - k*0.6931471803691238;
    lo := k*1.9082149292705877e-10;
    r := hi - lo;
    z := r*r;
    c := r - z*(0.16666666666666602 + z*(-0.0027777777777015593
       + z*(6.613756321437934e-5 + z*(-1.6533902205465252e-6 + z*4.1381367970572385e-8))));
    correction := r*c/(2-c) - lo + hi;
    y := 1 + correction;
  end reducedExp;

  function exponential "Scale exactly, splitting the power of two near the limits of binary64"
    input Real x;
    output Real y;
  protected
    Real a = abs(x);
    Integer k;
  algorithm
    if a >= 3.725293851175593e-9 and a < 708 then
      k := nearestExponent(x,a);
      y := reducedExp(x,k)*2.0^k;
    elseif x > 709.782712893384 then
      y := x*8.98846567431158e307;
    elseif x < -745.1332191019411 then
      y := 0.0;
    elseif a >= 708 then
      k := nearestExponent(x,a);
      y := reducedExp(x,k);
      // Only the final product may round a subnormal or overflow.
      if x < 0 then
        y := y*7.458340731200207e-155*2.0^(k+512);
      else
        y := y*1.3407807929942597e154*2.0^(k-512);
      end if;
    else
      y := 1.0+x;
    end if;
  end exponential;

  function squareError "Recover the rounding error of a scaled square"
    input Real x;
    input Real square;
    output Real residual;
  protected
    Real split = x*134217729.0;
    Real upper, lower;
  algorithm
    upper := (x-split) + split;
    lower := x-upper;
    residual := upper*upper - square + (2.0*upper)*lower + lower*lower;
  end squareError;

  function hypotenuse "Compute a norm without squaring unscaled extreme values"
    input Real u;
    input Real v;
    output Real norm;
  protected
    Real a = abs(u);
    Real b = abs(v);
    Real x, y, xx, yy, tail, scale;
  algorithm
    x := if a >= b then a else b;
    y := if a >= b then b else a;
    if a > 1.7976931348623157e308 then
      norm := a;
    elseif b > 1.7976931348623157e308 then
      norm := b;
    elseif y == 0 or y < x*5.421010862427522e-20 then
      norm := x;
    else
      scale := 1;
      if x >= 6.703903964971299e153 then
        scale := 5.260135901548374e210;
        x := x*1.90109156629516e-211;
        y := y*1.90109156629516e-211;
      elseif y < 3.4395525670743494e-136 then
        scale := 1.90109156629516e-211;
        x := x*5.260135901548374e210;
        y := y*5.260135901548374e210;
      end if;
      xx := x*x;
      yy := y*y;
      tail := squareError(y,yy) + squareError(x,xx) + yy;
      norm := scale*sqrt(tail+xx);
    end if;
  end hypotenuse;

  model Probe
    Real value = ElementaryBench.exponential(time);
    Real radius = ElementaryBench.hypotenuse(time,1);
  end Probe;
end ElementaryBench;
