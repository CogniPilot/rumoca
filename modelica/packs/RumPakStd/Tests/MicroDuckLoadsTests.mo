within RumPakStd.Tests;
model MicroDuckLoadsTests "The MicroDuck rope grip and flooded-chassis laws against hand-computed values"
  import L = RumPakStd.Worlds.Outdoor.Ocean.MicroDuckLoads;
  constant Real tolerance = 1e-12;
  // Rope 1 m above the beak: demand 210 N straight up, far beyond what the pads hold.
  constant Real jaw = 0.03;
  constant Real outward = 0.346/jaw*1.1 "Capacity when the pull leaves the throat (seating 0)";
  constant Real inward = 0.346/jaw*1.8 "Capacity when the pull seats the bar (seating 1)";
  Real force[3], utilization, capacity, demand[3], magnitude, seating;
  Real seatedForce[3], seatedUtilization, seatedCapacity, seatedDemand[3], seatedMagnitude, seated;
  Real idleForce[3], idleUtilization, idleCapacity, idleDemand[3], idleMagnitude, idleSeating;
  Real waterForce[3], waterTorque[3], immersed, dryForce[3], dryTorque[3], dryImmersed;
equation
  (force, utilization, capacity, demand, magnitude, seating) = L.ropeGrip({0,0,1}, zeros(3), zeros(3), zeros(3), {0,0,1}, jaw, true);
  (seatedForce, seatedUtilization, seatedCapacity, seatedDemand, seatedMagnitude, seated) = L.ropeGrip({0,0,1}, zeros(3), zeros(3), zeros(3), {0,0,-1}, jaw, true);
  (idleForce, idleUtilization, idleCapacity, idleDemand, idleMagnitude, idleSeating) = L.ropeGrip({0,0,1}, zeros(3), zeros(3), zeros(3), {0,0,1}, jaw, false);
  // Trunk origin at the surface: half immersed, moving 1 m/s east and turning at 2 rad/s.
  (waterForce, waterTorque, immersed) = L.floodedChassis(0, 0, {1,0,0}, {0,0,2});
  (dryForce, dryTorque, dryImmersed) = L.floodedChassis(-1, 0, {1,0,0}, {0,0,2});
  assert(max(abs(demand - {0,0,210})) < tolerance and abs(magnitude - 210) < tolerance and seating == 0,
    "demand is 210 N/m times the rope stretch");
  assert(abs(capacity - outward) < tolerance and abs(utilization - 210/outward) < 1e-10
    and max(abs(force - {0,0,outward})) < 1e-10, "an outward pull is capped at the pad friction capacity");
  assert(abs(seatedCapacity - inward) < tolerance and max(abs(seatedForce - {0,0,inward})) < 1e-10
    and seated == 1, "a pull into the throat seats the bar and raises the capacity");
  assert(max(abs(idleForce)) == 0 and idleUtilization == 0 and abs(idleCapacity - outward) < tolerance,
    "an inactive rope applies nothing but still reports the capacity");
  assert(abs(immersed - 0.5) < tolerance and max(abs(waterForce - {-3.6, 0, 0.5*1025*9.80665*0.00048})) < tolerance
    and max(abs(waterTorque - {0,0,-0.012})) < tolerance, "half-immersed buoyancy, quadratic drag and drag couple");
  assert(dryImmersed == 0 and max(abs(dryForce)) == 0 and max(abs(dryTorque)) == 0, "a dry chassis carries no water load");
end MicroDuckLoadsTests;
