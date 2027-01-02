within RumPakStd.Worlds.Ocean.ShipwreckFlow;
package CurrentSolver "Numerical kernels for the wreck current solver"
  model CurrentCondition = Rumoca.Marine.Environment.CurrentCondition;

  model Seawater = Rumoca.Marine.Environment.Seawater;

  model GridBlocks "Fixed ENU domains for the wake, hull and selected passage"
    input Real hullLower[3](each unit="m"), hullUpper[3](each unit="m");
    input Real focus[3](each unit="m");
    input Real bed(unit="m"), surface(unit="m");
    output Real lower[3,3](each unit="m"), upper[3,3](each unit="m");
    output Real spacing[3](each unit="m");
  protected
    Real length, beam, wakePadding, hullPadding;
    constant Real passageHalf[3]={2,1.6,1.4};
  equation
    length = max(hullUpper[1] - hullLower[1], hullUpper[2] - hullLower[2]);
    beam = min(hullUpper[1] - hullLower[1], hullUpper[2] - hullLower[2]);
    wakePadding = max(12, length);
    hullPadding = max(3, 0.8*beam);
    lower[1,:] = {hullLower[1] - wakePadding, hullLower[2] - wakePadding, bed};
    upper[1,:] = {hullUpper[1] + wakePadding, hullUpper[2] + wakePadding, surface};
    lower[2,:] = {hullLower[1] - hullPadding, hullLower[2] - hullPadding, bed};
    upper[2,:] = {hullUpper[1] + hullPadding, hullUpper[2] + hullPadding, surface};
    for axis in 1:3 loop
      lower[3,axis] = max(lower[2,axis], focus[axis] - passageHalf[axis]);
      upper[3,axis] = min(upper[2,axis], focus[axis] + passageHalf[axis]);
    end for;
    spacing = {if length > 30 then 1.5 else 1, 0.5, 0.1};
  end GridBlocks;

  model PlateLink "Two-sided segment intersection with a submerged plate"
    input Real startPoint[3], endPoint[3], triangle[3,3];
    output Boolean blocked;
  protected
    Real edgeA[3], edgeB[3], ray[3], determinant, denominator, p[3], q[3], r[3];
    Real u, v, distance;
    constant Real tolerance=1e-9;
  equation
    edgeA = triangle[2,:] - triangle[1,:];
    edgeB = triangle[3,:] - triangle[1,:];
    ray = endPoint - startPoint;
    p = cross(ray, edgeB);
    determinant = edgeA*p;
    denominator = if abs(determinant) > tolerance then determinant else 1;
    r = startPoint - triangle[1,:];
    q = cross(r, edgeA);
    u = (r*p)/denominator;
    v = (ray*q)/denominator;
    distance = (edgeB*q)/denominator;
    blocked = abs(determinant) > tolerance and u >= -tolerance and v >= -tolerance and
      u + v <= 1 + tolerance and distance >= -tolerance and distance <= 1 + tolerance;
  end PlateLink;

  model DeltaBlend "Fade a freestream-relative map patch into the background field"
    input Real background[3](each unit="m/s"), freestream[3](each unit="m/s");
    input Real delta[3](each unit="m/s");
    input Real edgeFraction "Distance from the patch edge divided by the fade width";
    output Real water[3](each unit="m/s");
  protected
    Real x, weight;
  equation
    x = min(1, max(0, edgeFraction));
    weight = x*x*(3 - 2*x);
    water = background + weight*(freestream + delta - background);
  end DeltaBlend;

  model Cell "D3Q19 collision with stationary walls and a velocity reservoir"
    input Real fromNeighbor[19], reflected[19];
    input Real wallMask[19], reservoirMask[19] "Zero or one for each link";
    input Real reservoirVelocity[3], viscosity, smagorinsky;
    output Real next[19], velocity[3], pressure;
  protected
    Real incoming[19], reservoir[19], unusedForce[3];
  equation
    reservoir = Rumoca.Marine.Propulsion.PropellerFlow.equilibrium(
      1, reservoirVelocity[1], reservoirVelocity[2], reservoirVelocity[3]);
    for direction in 1:19 loop
      incoming[direction] = wallMask[direction]*reflected[direction] +
        (1 - wallMask[direction])*((1 - reservoirMask[direction])*fromNeighbor[direction] +
          reservoirMask[direction]*reservoir[direction]);
    end for;
    (next, unusedForce, velocity, pressure) = Rumoca.Marine.Propulsion.PropellerFlow.collision(
      incoming, 0, 0, 0, 0, viscosity, smagorinsky, {1,1,1,0,0,0});
  end Cell;
  annotation(Documentation(info="<html>
<p><a href=\"modelica://RumPakStd.Worlds.Ocean.ShipwreckFlow.CurrentSolver.GridBlocks\">GridBlocks</a>
describes the wake, hull and local sampling regions in east, north, up metres.
<a href=\"modelica://RumPakStd.Worlds.Ocean.ShipwreckFlow.CurrentSolver.Cell\">Cell</a>
advances the lattice calculation using 19 distribution values per cell.</p>
<p>To combine a local current map with a background velocity, give
<a href=\"modelica://RumPakStd.Worlds.Ocean.ShipwreckFlow.CurrentSolver.DeltaBlend\">DeltaBlend</a>
a velocity difference relative to the freestream. At the edge the result is the
background. One fade width inside, it is the freestream plus the difference, in m/s.</p>
</html>"));
end CurrentSolver;
