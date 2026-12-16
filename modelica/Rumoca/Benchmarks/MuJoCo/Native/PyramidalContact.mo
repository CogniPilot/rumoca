// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package PyramidalContact "Native dense frictionless and pyramidal rigid contact rows"
  constant Real minimumValue = 1e-15;
  constant Real minimumFriction = 1e-5;
  constant Real minimumImpedance = 0.0001;
  constant Real maximumImpedance = 0.9999;

  function rowCount "Count the rows in a frictionless or pyramidal contact"
    input Integer dimension "MuJoCo contact dimension, one of 1, 3, 4, or 6";
    output Integer rows;
  algorithm
    assert(dimension == 1 or dimension == 3 or dimension == 4 or dimension == 6,
      "MuJoCo contact dimension must be 1, 3, 4, or 6");
    rows := if dimension == 1 then 1 else 2*(dimension - 1);
  end rowCount;

  function jacobian "Project noncommon ancestor axes onto the normal or cone edges"
    input Real axes[:, 6];
    input Boolean firstAffects[size(axes, 1)];
    input Boolean secondAffects[size(axes, 1)];
    input Real firstOffset[3], secondOffset[3];
    input Real frame[3, 3];
    input Real friction[5];
    input Integer dimension;
    output Real J[rowCount(dimension), size(axes, 1)];
  protected
    Real offset[3];
    Real column[3];
    Real angularColumn[3];
    Real localColumn[3];
    Real projected;
    Real coefficient;
  algorithm
    J := zeros(size(J, 1), size(axes, 1));
    for coordinate in 1:size(axes, 1) loop
      if firstAffects[coordinate] <> secondAffects[coordinate] then
        offset := if secondAffects[coordinate] then secondOffset else firstOffset;
        angularColumn := axes[coordinate, 1:3];
        column := axes[coordinate, 4:6] + SpatialGeometry.crossProduct(angularColumn, offset);
        if firstAffects[coordinate] then
          column := column*(-1);
          angularColumn := angularColumn*(-1);
        end if;
        if dimension == 1 then
          J[1, coordinate] := BLAS.dot3(frame[1, :], column);
        else
          localColumn := BLAS.multiply3(frame, column);
          for tangent in 1:dimension - 1 loop
            projected := if tangent <= 2 then localColumn[tangent + 1] else
              BLAS.dot3(frame[tangent - 2, :], angularColumn);
            coefficient := friction[tangent];
            J[2*tangent - 1, coordinate] := localColumn[1] + projected*coefficient;
            J[2*tangent, coordinate] := localColumn[1] + projected*(-coefficient);
          end for;
        end if;
      end if;
    end for;
  end jacobian;

  function impedance "Evaluate the native contact impedance at the signed distance"
    input Real solimp[5] "Clamped impedance parameters";
    input Real error "Signed distance minus margin";
    output Real value;
  protected
    Real x;
    Real a;
    Real b;
    Real y;
  algorithm
    if solimp[1] == solimp[2] or solimp[3] <= minimumValue then
      value := 0.5*(solimp[1] + solimp[2]);
    elseif error == 0 then
      value := solimp[1];
    elseif abs(error) >= solimp[3] then
      value := solimp[2];
    else
      x := abs(error)/solimp[3];
      if x >= 1 or x <= 0 then
        value := if x >= 1 then solimp[2] else solimp[1];
      else
        if solimp[5] == 1 then
          y := x;
        elseif solimp[5] == 2 then
          a := 1/solimp[4];
          b := 1/(1 - solimp[4]);
          y := if x <= solimp[4] then a*(x*x) else 1 - b*((1 - x)*(1 - x));
        elseif x <= solimp[4] then
          a := 1/power(solimp[4], solimp[5] - 1);
          y := a*power(x, solimp[5]);
        else
          b := 1/power(1 - solimp[4], solimp[5] - 1);
          y := 1 - b*power(1 - x, solimp[5]);
        end if;
        value := solimp[1] + y*(solimp[2] - solimp[1]);
      end if;
    end if;
  end impedance;

  function power "Evaluate the native power shortcuts before calling pow"
    input Real base;
    input Real exponent;
    output Real value;
  algorithm
    value := if exponent == 1 then base else if exponent == 2 then base*base else base^exponent;
  end power;

  function rowParameters "Compute common spring, damping and regularization for the contact rows"
    input Real rawReference[2];
    input Real rawImpedance[5];
    input Real friction "First, clamped tangential coefficient";
    input Real impedanceRatio;
    input Real translationalInverseWeight;
    input Real error;
    input Real stepSize;
    input Boolean referenceSafe;
    input Boolean frictional;
    output Real stiffness, damping, weight, regularization;
  protected
    Real reference[2];
    Real imp[5];
    Real dmax;
    Real diagonal;
    Real normalRegularization;
    Real effectiveFriction;
  algorithm
    reference := if (rawReference[1] > 0) <> (rawReference[2] > 0) then {0.02, 1}
      else rawReference;
    if referenceSafe and reference[1] > 0 then
      reference[1] := max(reference[1], 2*stepSize);
    end if;
    imp := {
      min(maximumImpedance, max(minimumImpedance, rawImpedance[1])),
      min(maximumImpedance, max(minimumImpedance, rawImpedance[2])),
      max(0, rawImpedance[3]),
      min(maximumImpedance, max(minimumImpedance, rawImpedance[4])),
      max(1, rawImpedance[5])};
    dmax := imp[2];
    if reference[1] > 0 then
      stiffness := 1/max(minimumValue, dmax*dmax*reference[1]*reference[1]*reference[2]*reference[2]);
      damping := 2/max(minimumValue, dmax*reference[1]);
    else
      stiffness := -reference[1]/max(minimumValue, dmax*dmax);
      damping := -reference[2]/max(minimumValue, dmax);
    end if;
    weight := impedance(imp, error);
    if frictional then
      diagonal := translationalInverseWeight + friction*friction*translationalInverseWeight;
      normalRegularization := max(minimumValue, (1 - weight)*diagonal/weight);
      effectiveFriction := if impedanceRatio == 1 then friction else
        friction*sqrt((normalRegularization/max(minimumValue, impedanceRatio))/normalRegularization);
      regularization := 2*effectiveFriction*effectiveFriction*normalRegularization;
    else
      regularization := max(minimumValue, (1 - weight)*translationalInverseWeight/weight);
    end if;
  end rowParameters;

  function assemble "Build the active contact rows and their reference acceleration"
    input Real axes[:, 6];
    input Real velocity[size(axes, 1)];
    input Boolean firstAffects[size(axes, 1)];
    input Boolean secondAffects[size(axes, 1)];
    input Real firstCenter[3], secondCenter[3], point[3], frame[3, 3];
    input Real distance, margin;
    input Real rawFriction[5], solref[2], solimp[5], impedanceRatio;
    input Real firstInverseWeight, secondInverseWeight, stepSize;
    input Boolean referenceSafe;
    input Integer dimension;
    output Real J[rowCount(dimension), size(axes, 1)];
    output Real rowVelocity[size(J, 1)], referenceAcceleration[size(J, 1)];
    output Real inverseRegularization[size(J, 1)], regularization[size(J, 1)];
  protected
    Real friction[5];
    Real stiffness, damping, weight, rowRegularization;
    Real error;
  algorithm
    friction := {max(minimumFriction, rawFriction[i]) for i in 1:size(rawFriction, 1)};
    J := jacobian(axes, firstAffects, secondAffects, point - firstCenter, point - secondCenter, frame,
      friction, dimension);
    rowVelocity := BLAS.multiply(J, velocity);
    error := distance - margin;
    (stiffness, damping, weight, rowRegularization) := rowParameters(solref, solimp,
      friction[1], impedanceRatio, (0 + firstInverseWeight) + secondInverseWeight, error, stepSize,
      referenceSafe, dimension > 1);
    for row in 1:size(J, 1) loop
      referenceAcceleration[row] := -damping*rowVelocity[row]
        - stiffness*weight*(error + 0.0*rowVelocity[row]);
    end for;
    regularization := fill(rowRegularization, size(J, 1));
    inverseRegularization := fill(1/rowRegularization, size(J, 1));
  end assemble;

  annotation(Documentation(info = "<html>
<p>Follows the dense, single-body-per-side frictionless and pyramidal paths and
non-metric reference constraint in
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_core_constraint.c\">MuJoCo 4.1.0</a>.
The caller supplies the resolved material, body ancestry and inverse
weights, and selects active contacts before assembling rows.</p>
</html>"));
end PyramidalContact;
