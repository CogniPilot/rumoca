// SPDX-License-Identifier: Apache-2.0
// Arithmetic order derived from MuJoCo 4.1.0, Copyright 2021 DeepMind Technologies Limited.
within Rumoca.Benchmarks.MuJoCo.Native;
package ContactRows "Native dense rigid contact rows"
  constant Real minimumValue = 1e-15;
  constant Real minimumFriction = 1e-5;
  constant Real minimumImpedance = 0.0001;
  constant Real maximumImpedance = 0.9999;

  function rowCount "Count the rows in the selected cone representation"
    input Integer dimension "MuJoCo contact dimension, one of 1, 3, 4, or 6";
    input Boolean elliptic = false;
    output Integer rows;
  algorithm
    assert(dimension == 1 or dimension == 3 or dimension == 4 or dimension == 6,
      "MuJoCo contact dimension must be 1, 3, 4, or 6");
    rows := if dimension == 1 or elliptic then dimension else 2*(dimension - 1);
  end rowCount;

  function jacobian "Project noncommon ancestor axes onto the normal or cone edges"
    input Real axes[:, 6];
    input Boolean firstAffects[size(axes, 1)];
    input Boolean secondAffects[size(axes, 1)];
    input Real firstOffset[3], secondOffset[3];
    input Real frame[3, 3];
    input Real friction[5];
    input Integer dimension;
    input Boolean elliptic;
    output Real J[rowCount(dimension, elliptic), size(axes, 1)];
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
          if elliptic then
            J[1, coordinate] := localColumn[1];
          end if;
          for tangent in 1:dimension - 1 loop
            projected := if tangent <= 2 then localColumn[tangent + 1] else
              BLAS.dot3(frame[tangent - 2, :], angularColumn);
            if elliptic then
              J[tangent + 1, coordinate] := projected;
            else
              coefficient := friction[tangent];
              J[2*tangent - 1, coordinate] := localColumn[1] + projected*coefficient;
              J[2*tangent, coordinate] := localColumn[1] + projected*(-coefficient);
            end if;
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

  function clampReference "Apply native sign and timestep rules to a reference pair"
    input Real raw[2], fallback[2];
    input Real stepSize;
    input Boolean referenceSafe;
    output Real reference[2];
  algorithm
    reference := if (raw[1] > 0) <> (raw[2] > 0) then fallback else raw;
    if referenceSafe and reference[1] > 0 then
      reference[1] := max(reference[1], 2*stepSize);
    end if;
  end clampReference;

  function dampingFromReference "Compute native damping for the standard or direct reference"
    input Real reference[2];
    input Real dmax;
    output Real damping;
  algorithm
    damping := if reference[2] > 0 then 2/max(minimumValue, dmax*reference[1])
      else -reference[2]/max(minimumValue, dmax);
  end dampingFromReference;

  function rowParameters "Compute the native spring, damping and impedance"
    input Real rawReference[2];
    input Real rawImpedance[5];
    input Real error;
    input Real stepSize;
    input Boolean referenceSafe;
    output Real stiffness, damping, weight, dmax;
  protected
    Real reference[2];
    Real imp[5];
  algorithm
    reference := clampReference(rawReference, {0.02, 1}, stepSize, referenceSafe);
    imp := {
      min(maximumImpedance, max(minimumImpedance, rawImpedance[1])),
      min(maximumImpedance, max(minimumImpedance, rawImpedance[2])),
      max(0, rawImpedance[3]),
      min(maximumImpedance, max(minimumImpedance, rawImpedance[4])),
      max(1, rawImpedance[5])};
    dmax := imp[2];
    if reference[1] > 0 then
      stiffness := 1/max(minimumValue, dmax*dmax*reference[1]*reference[1]*reference[2]*reference[2]);
    else
      stiffness := -reference[1]/max(minimumValue, dmax*dmax);
    end if;
    damping := dampingFromReference(reference, dmax);
    weight := impedance(imp, error);
  end rowParameters;

  function rowRegularization "Build the regularization and effective cone coefficient"
    input Integer dimension;
    input Boolean elliptic;
    input Real friction[5], impedanceRatio, translationalInverseWeight, weight;
    output Real regularization[rowCount(dimension, elliptic)];
    output Real mu;
  protected
    Real diagonal;
    Real normalRegularization;
    Real tangentRegularization;
    Real numerator;
  algorithm
    diagonal := translationalInverseWeight;
    regularization := zeros(size(regularization, 1));
    if dimension > 1 and not elliptic then
      diagonal := diagonal + friction[1]*friction[1]*translationalInverseWeight;
    end if;
    normalRegularization := max(minimumValue, (1 - weight)*diagonal/weight);
    mu := 0;
    if dimension == 1 then
      regularization[1] := normalRegularization;
    elseif elliptic then
      tangentRegularization := if impedanceRatio == 1 then normalRegularization else
        normalRegularization/max(minimumValue, impedanceRatio);
      mu := if tangentRegularization == normalRegularization then friction[1] else
        friction[1]*sqrt(tangentRegularization/normalRegularization);
      regularization[1] := normalRegularization;
      regularization[2] := tangentRegularization;
      numerator := (tangentRegularization*friction[1])*friction[1];
      for tangent in 2:dimension - 1 loop
        if friction[1] == 1 and friction[tangent] == 1 then
          regularization[tangent + 1] := tangentRegularization;
        elseif tangent > 2 and friction[tangent] == friction[tangent - 1] then
          regularization[tangent + 1] := regularization[tangent];
        else
          regularization[tangent + 1] := numerator/(friction[tangent]*friction[tangent]);
        end if;
      end for;
    else
      mu := if impedanceRatio == 1 then friction[1] else
        friction[1]*sqrt((normalRegularization/max(minimumValue, impedanceRatio))/normalRegularization);
      regularization := fill(2*mu*mu*normalRegularization, size(regularization, 1));
    end if;
  end rowRegularization;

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
    input Boolean elliptic = false;
    input Real solrefFriction[2] = {0, 0};
    output Real J[rowCount(dimension, elliptic), size(axes, 1)];
    output Real rowVelocity[size(J, 1)], referenceAcceleration[size(J, 1)];
    output Real inverseRegularization[size(J, 1)], regularization[size(J, 1)];
    output Real friction[5], mu;
  protected
    Real stiffness, damping, weight, dmax;
    Real error;
    Real tangentReference[2];
    Real tangentDamping;
  algorithm
    friction := {max(minimumFriction, rawFriction[i]) for i in 1:size(rawFriction, 1)};
    J := jacobian(axes, firstAffects, secondAffects, point - firstCenter, point - secondCenter, frame,
      friction, dimension, elliptic);
    rowVelocity := BLAS.multiply(J, velocity);
    error := distance - margin;
    (stiffness, damping, weight, dmax) := rowParameters(solref, solimp, error, stepSize, referenceSafe);
    tangentReference := clampReference(solrefFriction, {0, 0}, stepSize, referenceSafe);
    tangentDamping := if tangentReference[1] == 0 and tangentReference[2] == 0 then damping
      else dampingFromReference(tangentReference, dmax);
    (regularization, mu) := rowRegularization(dimension, elliptic, friction, impedanceRatio,
      (0 + firstInverseWeight) + secondInverseWeight, weight);
    referenceAcceleration := zeros(size(J, 1));
    inverseRegularization := zeros(size(J, 1));
    for row in 1:size(J, 1) loop
      if elliptic and row > 1 then
        referenceAcceleration[row] := -tangentDamping*rowVelocity[row]
          - 0.0*weight*(0.0 + 0.0*rowVelocity[row]);
      else
        referenceAcceleration[row] := -damping*rowVelocity[row]
          - stiffness*weight*(error + 0.0*rowVelocity[row]);
      end if;
      inverseRegularization[row] := 1/regularization[row];
    end for;
  end assemble;

  annotation(Documentation(info = "<html>
<p>Follows the dense, single-body-per-side contact paths and
non-metric reference constraint in
<a href=\"https://github.com/google-deepmind/mujoco/blob/4.1.0/src/engine/engine_core_constraint.c\">MuJoCo 4.1.0</a>.
The caller supplies the resolved material, body ancestry and inverse
weights, and selects active contacts before assembling rows.</p>
</html>"));
end ContactRows;
