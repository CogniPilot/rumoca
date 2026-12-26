// SPDX-License-Identifier: Apache-2.0
within RumPakStd.Entities.AgibotA3Ultra;
record Geometry "Reduced body tree with optional neck lidar mount"
  extends Rumoca.MultiBodyLie.FloatingTree(spheres(min=1));
  parameter Integer lidarIndex(min=0,max=opticalCount)=0 "Index in the optical mounts, zero when absent";
end Geometry;
