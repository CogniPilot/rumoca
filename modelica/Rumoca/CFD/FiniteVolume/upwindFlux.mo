// SPDX-License-Identifier: Apache-2.0
within Rumoca.CFD.FiniteVolume;
function upwindFlux "First-order donor-cell transport across an oriented face"
  input Real flowRate "Signed carrier flux, positive from owner to neighbour";
  input Real ownerValue[:] "Transported components at the owner";
  input Real neighbourValue[size(ownerValue, 1)] "Transported components at the neighbour";
  output Real transfer[size(ownerValue, 1)] "Oriented flux of each component";
algorithm
  transfer := flowRate * (if flowRate >= 0 then ownerValue else neighbourValue);
  annotation(Inline=true, Documentation(info="<html>
<p>Subtract this flux from the owner balance and add it to the neighbour balance.
For a boundary, pass the interior value first and the imposed exterior value second.
A one-element array transports a scalar. With a volumetric flow in m3/s and velocity in m/s,
the returned kinematic momentum flux is in m4/s2. With a normal speed the result is per unit face area.</p>
<p>First-order upwind introduces numerical diffusion.
See <a href='https://doc.cfd.direct/notes/cfd-general-principles/upwind-scheme'>CFD Direct, Upwind scheme</a>.</p></html>"));
end upwindFlux;
