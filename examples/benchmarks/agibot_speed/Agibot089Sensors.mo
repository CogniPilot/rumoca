// SPDX-License-Identifier: Apache-2.0
// Equations adapted from MuJoCo Warp 4.1.0, sensor.py and math.py.
// Copyright 2025 The Newton Developers.
model Agibot089Sensors "Joint and inertial observations for SONIC 089"
  import Frames = Rumoca.Benchmarks.MuJoCo.Warp.QuaternionKinematics;
  import Rumoca.Benchmarks.MuJoCo.Warp.SpatialGeometry.crossProduct;
  import Rumoca.MathUtilities.fusedMultiplyAdd;

  function realReading
    input Real value, cutoff;
    output Real reading;
  algorithm
    reading := if cutoff > 0 then min(max(value, -cutoff), cutoff) else value;
  end realReading;

  function projectToSite
    input Real frame[3, 3], vector[3];
    output Real local[3];
  algorithm
    for axis in 1:3 loop
      local[axis] := fusedMultiplyAdd(frame[3, axis], vector[3],
        fusedMultiplyAdd(frame[1, axis], vector[1], frame[2, axis]*vector[2]));
    end for;
  end projectToSite;

  function centroidToSite
    input Real motion[6], offset[3];
    output Real linear[3];
  algorithm
    linear := motion[4:6] - crossProduct(offset, motion[1:3]);
  end centroidToSite;

  function gyro
    input Real orientation[4], velocity[6];
    output Real angular[3];
  algorithm
    angular := projectToSite(Frames.rotationMatrix(orientation), velocity[1:3]);
  end gyro;

  function velocimeter
    input Real orientation[4], velocity[6], site[3], centroid[3];
    output Real linear[3];
  algorithm
    linear := projectToSite(Frames.rotationMatrix(orientation), centroidToSite(velocity, site - centroid));
  end velocimeter;

  function accelerometer
    input Real orientation[4], velocity[6], acceleration[6], site[3], centroid[3];
    output Real specificForce[3];
  protected
    Real frame[3, 3];
    Real offset[3];
    Real angular[3];
    Real linear[3];
    Real acc[3];
  algorithm
    frame := Frames.rotationMatrix(orientation);
    offset := site - centroid;
    angular := projectToSite(frame, velocity[1:3]);
    linear := projectToSite(frame, centroidToSite(velocity, offset));
    acc := projectToSite(frame, centroidToSite(acceleration, offset));
    specificForce := acc + crossProduct(angular, linear);
  end accelerometer;

  input Real orientation[4] = {1, 0, 0, 0};
  input Real velocity[6] = zeros(6), acceleration[6] = zeros(6);
  input Real site[3] = zeros(3), centroid[3] = zeros(3);
  input Real value = 0, cutoff = 0;
  output Real scalarReading = realReading(value, cutoff);
  output Real angular[3] = gyro(orientation, velocity);
  output Real linear[3] = velocimeter(orientation, velocity, site, centroid);
  output Real specificForce[3] = accelerometer(orientation, velocity, acceleration, site, centroid);
end Agibot089Sensors;
