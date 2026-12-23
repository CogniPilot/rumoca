// SPDX-License-Identifier: Apache-2.0
// Filter arithmetic adapted from MuJoCo Warp 4.1.0, collision_driver.py.
// Copyright 2025 The Newton Developers.
model Agibot089Broadphase "Plane, sphere, and six-axis oriented box checks for SONIC 089"
  import Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics.rotationMatrix;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function dot3
    input Real a[3], b[3];
    output Real value;
  algorithm
    value := fusedMultiplyAdd(a[3], b[3], fusedMultiplyAdd(a[1], b[1], a[2]*b[2]));
  end dot3;

  function planeFilter
    input Real radius, margin1, gap1, margin2, gap2;
    input Real floorPosition[3], otherPosition[3], floorOrientation[4];
    output Boolean overlaps;
  protected
    Real rotation[3, 3];
  algorithm
    rotation := rotationMatrix(floorOrientation);
    overlaps := dot3(otherPosition - floorPosition, rotation[:, 3]) <= radius + (margin1 + gap1) + (margin2 + gap2);
  end planeFilter;

  function sphereFilter
    input Real radius1, radius2, margin1, gap1, margin2, gap2;
    input Real position1[3], position2[3];
    output Boolean overlaps;
  protected
    Real difference[3], bound;
  algorithm
    bound := radius1 + radius2 + (margin1 + gap1) + (margin2 + gap2);
    difference := position2 - position1;
    overlaps := dot3(difference, difference) <= bound*bound;
  end sphereFilter;

  function worldBoxCenter
    input Real localCenter[3], position[3], rotation[3, 3];
    output Real center[3];
  algorithm
    for row in 1:3 loop
      center[row] := fusedMultiplyAdd(rotation[row, 3], localCenter[3],
        fusedMultiplyAdd(rotation[row, 2], localCenter[2], rotation[row, 1]*localCenter[1])) + position[row];
    end for;
  end worldBoxCenter;

  function projectedRadius
    input Real extent[3], rotation[3, 3], axis[3];
    output Real radius;
  algorithm
    radius := abs(extent[1]*dot3(rotation[:, 1], axis)) + abs(extent[2]*dot3(rotation[:, 2], axis))
      + abs(extent[3]*dot3(rotation[:, 3], axis));
  end projectedRadius;

  function separatedOnAxis
    input Real center1[3], center2[3], extent1[3], extent2[3], rotation1[3, 3], rotation2[3, 3], axis[3];
    input Real margin;
    output Boolean separated;
  algorithm
    separated := projectedRadius(extent1, rotation1, axis) + projectedRadius(extent2, rotation2, axis) + margin
      < abs(dot3(center2, axis) - dot3(center1, axis));
  end separatedOnAxis;

  function boxFilter
    input Real localCenter1[3], extent1[3], position1[3], orientation1[4];
    input Real localCenter2[3], extent2[3], position2[3], orientation2[4];
    input Real margin1, gap1, margin2, gap2;
    output Boolean overlaps;
  protected
    Real rotation1[3, 3], rotation2[3, 3], center1[3], center2[3], margin;
  algorithm
    rotation1 := rotationMatrix(orientation1);
    rotation2 := rotationMatrix(orientation2);
    center1 := worldBoxCenter(localCenter1, position1, rotation1);
    center2 := worldBoxCenter(localCenter2, position2, rotation2);
    margin := (margin1 + gap1) + (margin2 + gap2);
    overlaps := false;
    for axis in 1:3 loop
      if separatedOnAxis(center1, center2, extent1, extent2, rotation1, rotation2, rotation1[:, axis], margin) then
        return;
      end if;
    end for;
    for axis in 1:3 loop
      if separatedOnAxis(center1, center2, extent1, extent2, rotation1, rotation2, rotation2[:, axis], margin) then
        return;
      end if;
    end for;
    overlaps := true;
  end boxFilter;

  input Real radius1 = 1, radius2 = 1, margin1 = 0, gap1 = 0, margin2 = 0, gap2 = 0;
  input Real position1[3] = zeros(3), position2[3] = zeros(3);
  input Real center1[3] = zeros(3), center2[3] = zeros(3), extent1[3] = ones(3), extent2[3] = ones(3);
  input Real orientation1[4] = {1, 0, 0, 0}, orientation2[4] = {1, 0, 0, 0};
  output Boolean plane, sphere, box;
protected
  Clock tick = Clock(1, 200);
equation
  when tick then
    plane = planeFilter(sample(radius2), sample(margin1), sample(gap1), sample(margin2), sample(gap2),
      sample(position1), sample(position2), sample(orientation1));
    sphere = sphereFilter(sample(radius1), sample(radius2), sample(margin1), sample(gap1),
      sample(margin2), sample(gap2), sample(position1), sample(position2));
    box = boxFilter(sample(center1), sample(extent1), sample(position1), sample(orientation1),
      sample(center2), sample(extent2), sample(position2), sample(orientation2),
      sample(margin1), sample(gap1), sample(margin2), sample(gap2));
  end when;
end Agibot089Broadphase;
