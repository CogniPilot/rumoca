// SPDX-License-Identifier: Apache-2.0
within Rumoca.Tests;
package WaterGridTests "Wave field samples in a world and aboard a vessel"
  import Rumoca.Marine.Environment.elevationAt;
  import Rumoca.Marine.Environment.packedElevation;

  model Suite
    constant Real grid[2,3]=[1,2,4;5,6,8];
    constant Real data[9]={98,99,1,2,4,5,6,8,100};
    Real east=24*time-12;
    Real north=15*time-7;
    Real height=elevationAt(grid,east,north,6);
    Real packed=packedElevation(data,2,2,3,east,north,6);
  equation
    assert(abs(height-packed)<1e-12,"Field sample disagrees with vessel tile");
    assert(abs(packedElevation(data,2,2,3,-1,-1.5,6)-4.5)<1e-12,
      "Bilinear sample should wrap across both tile boundaries");
    assert(abs(packedElevation(data,2,2,3,6,6,6)-1)<1e-12,"Sample at the period wraps to the first corner");
    assert(abs(packedElevation(data,2,1,1,east,north,6)-1)<1e-12,"Single-point field should stay constant");
  end Suite;
end WaterGridTests;
