// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
package WaterGridTests "Wave field samples in a world and aboard a vessel"
  import Rumoca.Marine.Environment.elevationAt;
  import Rumoca.Marine.Environment.packedElevation;
  import Rumoca.Rendering.WaterGrid;
  import Rumoca.Rendering.WaterQuery;

  model Channel "A ripple follows the current without wind in a sheltered straight channel"
    extends Rumoca.Rendering.WaterView.WaterReflection(
      windE=0,windN=0,currentE=-.4,currentN=-.9,bend=0,shelter=1,
      range_m=10,deDx=.01,dnDx=0,deDy=0,dnDy=.01,
      slopeE=0,slopeN=0,wakeE=0,wakeN=0,viewE=0,viewN=0,viewU=1,sunE=0,sunN=0,sunU=1);
  end Channel;

  model Suite
    constant Real grid[2,3]=[1,2,4;5,6,8];
    constant Real data[9]={98,99,1,2,4,5,6,8,100};
    Real east=24*time-12;
    Real north=15*time-7;
    Real height=elevationAt(grid,east,north,6);
    Real packed=packedElevation(data,2,2,3,east,north,6);
    WaterGrid mesh(eastUnit=0,northUnit=0,eyeEast=east,eyeNorth=north,period=64,count=32);
    WaterQuery.WaterCell probe(east=mesh.east,north=mesh.north,spacing=2);
    WaterQuery.PeriodicCell seam(east=-.5,north=64.5,period=64,count=32);
    WaterQuery.PeriodicCell spectrum(east=256,north=-128,period=128,count=64);
    WaterQuery.PeriodicCell disabled(east=12,north=-7,period=0,count=64);
    Channel upstream(east=2,north=4,clock_s=0);
    Channel downstream(east=2-.4*time,north=4-.9*time,clock_s=time);
    Channel still(east=2,north=4,clock_s=1);
    Rumoca.Rendering.Suspension.BayWater tide;
    Rumoca.Rendering.WaterFacets distant(east=750,north=990,clock_s=time,windEast=4,windNorth=2,
      range_m=10000,deDx=400,dnDx=0,deDy=0,dnDy=400);
  equation
    assert(abs(tide.bend)*tide.radius<1e-9 and tide.east>0,
      "Tidal flow across an open bay carries no cross-channel slope amplification");
    assert(abs(distant.eastSlope)+abs(distant.northSlope)<1e-9,
      "Wave groups smaller than the pixel footprint leave the horizon smooth");
    assert(abs(upstream.rayE-downstream.rayE)+abs(upstream.rayN-downstream.rayN)<1e-9,
      "The reflected direction should travel with the water");
    assert(abs(upstream.rayE-still.rayE)+abs(upstream.rayN-still.rayN)>1e-4,
      "A fixed observer sees moving ripples even in calm air");
    assert(abs(height-packed)<1e-12,"Field sample disagrees with vessel tile");
    assert(abs(packedElevation(data,2,2,3,-1,-1.5,6)-4.5)<1e-12,
      "Bilinear sample should wrap across both tile boundaries");
    assert(abs(packedElevation(data,2,2,3,6,6,6)-1)<1e-12,"Sample at the period wraps to the first corner");
    assert(abs(packedElevation(data,2,1,1,east,north,6)-1)<1e-12,"Single-point field should stay constant");
    assert(abs(mesh.column-probe.column)<1e-12 and abs(mesh.row-probe.row)<1e-12,
      "Camera mesh and surface probe should sample the same incident grid");
    assert(abs(seam.column-31.75)<1e-12 and abs(seam.row-.25)<1e-12 and
      abs(32*seam.u-32.25)<1e-12 and abs(32*seam.v-.75)<1e-12,
      "A sample across the seam should interpolate between the last and first texel centres");
    assert(abs(spectrum.column)+abs(spectrum.row)<1e-12 and
      abs(64*spectrum.u-.5)+abs(64*spectrum.v-.5)<1e-12,
      "Whole periods in either direction should reach the centre of the first spectral texel");
    assert(abs(disabled.column)+abs(disabled.row)<1e-12,
      "A disabled field should retain a finite sample location");
  end Suite;
  annotation(Documentation(info="<html>
<p>The straight channel isolates current from wind.
<a href=\"modelica://Rumoca.Tests.WaterGridTests.Suite\">Suite</a> compares field elevation
with the packed vessel tile and checks periodic interpolation. A sample one period away must
return the first corner value.</p>
</html>"));
end WaterGridTests;
