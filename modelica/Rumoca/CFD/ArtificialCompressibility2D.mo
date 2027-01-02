// SPDX-License-Identifier: Apache-2.0
within Rumoca.CFD;
package ArtificialCompressibility2D "Nondimensional Cartesian velocity-pressure stencil"
  function transport "Interior momentum rate for either planar velocity component"
    input Real value,u,v,west,east,south,north,pMinus,pPlus,h,nu,damping;
    output Real rate;
  algorithm
    rate:=-(u*(east-west)+v*(north-south)+pPlus-pMinus)/(2*h)
      +nu*(east+west+north+south-4*value)/h^2-damping*value;
  end transport;
  function pressureRate "Artificial compressibility with pressure diffusion"
    input Real q,west,east,south,north,uWest,uEast,vSouth,vNorth,h,nu,betaSquared;
    output Real rate;
  algorithm
    rate:=-betaSquared*(uEast-uWest+vNorth-vSouth)/(2*h)+nu*(west+east+south+north-4*q)/h^2;
  end pressureRate;
  annotation(Documentation(info="<html>
<p>These functions return nondimensional rates at one interior grid point. Use
<a href=\"modelica://Rumoca.CFD.ArtificialCompressibility2D.transport\">transport</a>
once per velocity component, with the pressure difference taken along that component's
axis. Supply positive grid spacing, neighbouring values and boundary treatment in the
calling scheme. A uniform field with zero damping has zero transport rate.</p>
</html>"));
end ArtificialCompressibility2D;
