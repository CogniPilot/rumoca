// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
record Geometry "Reduced body tree with optional neck lidar mount"
  extends Rumoca.MultiBodyLie.FloatingTree(spheres(min=1));
  parameter Integer lidarIndex(min=0,max=opticalCount)=0 "Index in the optical mounts, zero when absent";
  parameter Integer shellCount(min=0)=0 "Link collision frames from the MJCF profile" annotation(Evaluate=true);
  parameter Integer shellBody[shellCount](each min=1,each max=bodies)=fill(1,shellCount);
  parameter Boolean shellBox[shellCount]=fill(false,shellCount) "True for a box, false for a capsule";
  parameter Real shellR[shellCount,3]=zeros(shellCount,3) "Shape centre in link coordinates";
  parameter Real shellT[shellCount,3,3]=fill([1.0,0,0;0,1,0;0,0,1],shellCount) "Link to shape axes";
  parameter Real shellSize[shellCount,3]=zeros(shellCount,3);
end Geometry;
