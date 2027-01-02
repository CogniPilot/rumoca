// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Hydrodynamics;
function ellipsoidWetFraction "Submerged volume fraction of a locally ellipsoidal section"
  input Real depth,r;
  output Real fraction;
protected Real h;
algorithm
  h:=min(1,max(-1,depth/r));
  fraction:=.5+.75*h-.25*h^3;
  annotation(Documentation(info="<html>
<p>Pass the centre depth below the waterline and a positive vertical radius in the same
units. A centre on the waterline gives 0.5. When the centre is one radius below the
surface the entire section is submerged, and greater depths still return 1.</p>
</html>"));
end ellipsoidWetFraction;
