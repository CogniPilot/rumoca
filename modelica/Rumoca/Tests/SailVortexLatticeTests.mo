within Rumoca.Tests;
model SailVortexLatticeTests "Steady lift scales with dynamic pressure"
  constant Real panel[1,4,3]={{{0,0,0},{1,0,0},{1,0,1},{0,0,1}}};
  Real force[1,3], doubleForce[1,3], levelForce[1,3];
  Real effectiveAir[1,3], doubleAir[1,3], levelAir[1,3];
  Real gamma[1], doubleGamma[1], levelGamma[1];
equation
  (force,effectiveAir,gamma)=Marine.Sailing.SailVortexLattice.solve(panel,{{3,1,0}},{1,0,0});
  (doubleForce,doubleAir,doubleGamma)=Marine.Sailing.SailVortexLattice.solve(panel,{{6,2,0}},{1,0,0});
  (levelForce,levelAir,levelGamma)=Marine.Sailing.SailVortexLattice.solve(panel,{{3,0,0}},{1,0,0});
  assert(abs(gamma[1])>0.01 and abs(doubleGamma[1]-2*gamma[1])<1e-8,"Circulation scales with inlet speed");
  assert(max(abs(doubleForce-4*force))<1e-8,"Panel loading scales with dynamic pressure");
  assert(abs(levelGamma[1])<1e-8 and max(abs(levelForce))<1e-8,"A coplanar inlet has zero loading");
end SailVortexLatticeTests;
