// SPDX-License-Identifier: Apache-2.0
within Rumoca.Marine.Hydrodynamics;
function ellipsoidWetFraction "Submerged volume fraction of a locally ellipsoidal section"
  input Real depth,r;
  output Real fraction;
protected Real h;
algorithm
  h:=min(1,max(-1,depth/r));
  fraction:=.5+.75*h-.25*h^3;
end ellipsoidWetFraction;
