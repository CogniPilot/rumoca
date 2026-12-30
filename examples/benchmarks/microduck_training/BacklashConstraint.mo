// SPDX-License-Identifier: Apache-2.0
// Copyright 2026 CogniPilot Foundation.
// Modelica adaptation of MuJoCo Warp 3.8.1 constraint.py (_efc_row,
// _friction_dof, _limit_slide_hinge, _efc_contact_jac_sparse,
// _efc_contact_update), support.py (jac_dof) and collision_core.py
// (contact_params). Copyright 2025 The Newton Developers.
within;
model BacklashConstraint "Rigid sparse constraint operators for the Velocity2 deployment"
  import Rumoca.MathUtilities.fusedMultiplyAdd;
  import Rows = Rumoca.Benchmarks.MuJoCo.Warp.ContactRows;
  import Geometry = Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry;
  import Material = Rumoca.Benchmarks.MuJoCo.Warp.ContactMaterial;

  function parameters "The pinned rigid materials all have equal mixing weights"
    input Integer priority[2];
    input Real friction[2,3], reference[2,2], impedance[2,5];
    output Real pair[14];
  algorithm
    pair := Material.implicitPair(priority,{3,3},friction,reference,impedance,zeros(2));
  end parameters;

  function terms
    input Real position, margin, speed, weight, reference[2], impedance[5], dt;
    output Real row[5] "Position, margin, velocity, reference acceleration, inverse regularization";
  protected
    Real kbi[3];
  algorithm
    kbi := Rows.stiffnessDampingImpedance(reference,impedance,position,dt,true);
    row[1:3] := {position + margin,margin,speed};
    row[4] := fusedMultiplyAdd(-kbi[1]*kbi[3],position,-kbi[2]*speed);
    row[5] := 1/max(weight*(1-kbi[3])/kbi[3],1e-15);
  end terms;

  function dryFriction
    input Real speed, weight, reference[2], impedance[5], dt;
    output Real row[5];
  algorithm
    row := terms(0,0,speed,weight,reference,impedance,dt);
  end dryFriction;

  function hingeLimit
    input Real coordinate, speed, bounds[2], margin, weight, reference[2], impedance[5], dt;
    output Real row[6] "Zero Jacobian for an inactive stop, then the row terms";
  protected
    Real lower, upper, gap;
  algorithm
    lower := coordinate-bounds[1];
    upper := bounds[2]-coordinate;
    gap := min(lower,upper)-margin;
    row := zeros(6);
    if gap < 0 then
      row[1] := if lower < upper then 1 else -1;
      row[2:6] := terms(gap,margin,row[1]*speed,weight,reference,impedance,dt);
    end if;
  end hingeLimit;

  function projection
    input Real frame[3], motion[3];
    output Real value;
  algorithm
    value := 0;
    for k in 1:3 loop
      value := fusedMultiplyAdd(frame[k],motion[k],value);
    end for;
  end projection;

  function sparseEntry "One non-common axis in the descending pair of ancestor paths"
    input Real axis[6], point[3], center[3], normal[3], tangent[3], friction;
    input Integer bodySide, edge;
    input Real previous, speed;
    output Real column[2] "Jacobian entry and accumulated velocity in descending DOF order";
  protected
    Real motion[3], n, t;
  algorithm
    // The shared prefix has been excluded. Exactly one body contributes.
    motion := axis[4:6]+Geometry.crossProduct(axis[1:3],point-center);
    if bodySide == 1 then
      motion := zeros(3)-motion;
    end if;
    n := projection(normal,motion);
    t := projection(tangent,motion);
    // Warp 3.8.1 rounds the friction product before selecting the pyramid
    // edge sign. It then accumulates J times velocity with an FMA.
    t := t*friction;
    column[1] := if mod(edge,2)==0 then n + t else n - t;
    column[2] := fusedMultiplyAdd(column[1],speed,previous);
  end sparseEntry;

  function contactRow
    input Real distance, speed, weight1, weight2, friction, ratio, reference[2], impedance[5], dt;
    output Real row[5];
  protected
    Real weight;
  algorithm
    weight := Rows.pyramidalInverseWeight(weight1+weight2,friction,ratio);
    row := terms(distance,0,speed,weight,reference,impedance,dt);
  end contactRow;

  input Integer priority[2] = {0,0}, side = 2, edge = 0;
  input Real coefficients[2,3] = ones(2,3), references[2,2] = ones(2,2), impedances[2,5] = ones(2,5);
  input Real speed = 0, weight = 1, reference[2] = {0.02,1}, impedance[5] = {0.9,0.95,0.001,0.5,2};
  input Real dt = 0.005, position = 0, bounds[2] = {-1,1}, margin = 0;
  input Real axis[6] = zeros(6), point[3] = zeros(3), center[3] = zeros(3);
  input Real normal[3] = {0,0,1}, tangent[3] = {1,0,0}, friction = 1, previous = 0;
  input Real distance = 0, otherWeight = 0, ratio = 1;
  output Real pair[14] = parameters(priority,coefficients,references,impedances);
  output Real dry[5] = dryFriction(speed,weight,reference,impedance,dt);
  output Real limit[6] = hingeLimit(position,speed,bounds,margin,weight,reference,impedance,dt);
  output Real column[2] = sparseEntry(axis,point,center,normal,tangent,friction,side,edge,previous,speed);
  output Real contact[5] = contactRow(distance,column[2],weight,otherWeight,friction,ratio,reference,impedance,dt);
end BacklashConstraint;
