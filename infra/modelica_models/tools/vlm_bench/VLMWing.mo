// SPDX-License-Identifier: Apache-2.0
// Wing of the vortex-lattice solver-comparison ladder, solved with Rumoca.CFD.VortexLattice.
function wingCorners "Uniform lattice on a tapered swept flat-plate wing, full span"
  input Integer nc "Chordwise panels";
  input Integer ns "Spanwise panels per semispan";
  input Real semispan, rootChord, tipChord, sweep;
  output Real corners[2*nc*ns,4,3];
protected
  Real y0, y1, x0, x1, c0, c1;
algorithm
  for s in 1:2*ns loop
    y0 := -semispan + semispan*(s-1)/ns;
    y1 := -semispan + semispan*s/ns;
    x0 := abs(y0)*tan(sweep);
    x1 := abs(y1)*tan(sweep);
    c0 := rootChord + (tipChord-rootChord)*abs(y0)/semispan;
    c1 := rootChord + (tipChord-rootChord)*abs(y1)/semispan;
    for c in 1:nc loop
      corners[(s-1)*nc+c,1,:] := {x0+(c-1)*c0/nc, y0, 0};
      corners[(s-1)*nc+c,2,:] := {x0+c*c0/nc, y0, 0};
      corners[(s-1)*nc+c,3,:] := {x1+c*c1/nc, y1, 0};
      corners[(s-1)*nc+c,4,:] := {x1+(c-1)*c1/nc, y1, 0};
    end for;
  end for;
end wingCorners;

function wingCoefficients "Lift and near-field induced drag coefficients of the wing"
  input Integer nc, ns;
  input Real alphaDeg, speed, density, area;
  output Real CL, CDi;
protected
  Real alpha=alphaDeg*3.141592653589793/180;
  Real force[2*nc*ns,3], effectiveAir[2*nc*ns,3], circulation[2*nc*ns];
algorithm
  (force, effectiveAir, circulation) := Rumoca.CFD.VortexLattice.solve(
    wingCorners(nc, ns, 5, 1.5, 0.6, 25*3.141592653589793/180),
    fill({speed*cos(alpha), 0, speed*sin(alpha)}, 2*nc*ns), {1, 0, 0}, fill(true, 2*nc*ns), density);
  CL := sum(force[:,3]*cos(alpha) - force[:,1]*sin(alpha))/(0.5*density*speed^2*area);
  CDi := sum(force[:,1]*cos(alpha) + force[:,3]*sin(alpha))/(0.5*density*speed^2*area);
end wingCoefficients;

model VLMWing "Zephyr solver-comparison wing on Rumoca.CFD.VortexLattice"
  parameter Integer nc(min=1)=4 "Chordwise panels" annotation(Evaluate=true);
  parameter Integer ns(min=1)=8 "Spanwise panels per semispan" annotation(Evaluate=true);
  input Real alphaDeg=5;
  output Real CL, CDi;
equation
  (CL, CDi) = wingCoefficients(nc, ns, alphaDeg, 50, 1.225, 10.5);
end VLMWing;
