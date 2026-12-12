// SPDX-License-Identifier: Apache-2.0
within Rumoca.Simulation.Robotics;
partial model SurfaceContactInputs "Contacts sampled by the scene against fixed surfaces for one system"
  parameter Integer contactCapacity(min=1) = 1 annotation(Evaluate=true);
  input Integer activeContacts(min=0,max=contactCapacity) = 0 "Length of the active prefix";
  input Real contactPoint[contactCapacity,3](each unit="m") = zeros(contactCapacity,3) "World-space contact points";
  input Real contactNormal[contactCapacity,3] = zeros(contactCapacity,3) "Unit normals from surface to system";
  input Real contactGap[contactCapacity](each unit="m") = zeros(contactCapacity) "Signed distance, negative for penetration";
  input Integer contactBody[contactCapacity] = fill(1,contactCapacity) "One-based body index in the receiving system";
end SurfaceContactInputs;
