within Rumoca.Tests;
model UnsteadyVortexLatticeTests "Shared filaments of the ring lattice and wake give the ring-by-ring velocity"
  Real gap, nudgedGap;
  Integer count, nudgedCount;
equation
  (gap,count)=Assertions.latticeFilamentGap(0);
  (nudgedGap,nudgedCount)=Assertions.latticeFilamentGap(1e-15);
  assert(gap<1e-13,"Shared filaments reproduce the ring-by-ring velocity");
  // Spanwise: 2 bands x (3 cells + 1 + 3 wake rows), the trailing edge merged with the first wake row;
  // chordwise: (2 bands + 1) x (3 cells + 3 wake rows). Every shared filament once: 14 + 18.
  assert(count==32,"Each shared filament is merged once");
  assert(nudgedGap<1e-13 and nudgedCount==count+2,"Filaments that differ by a bit are evaluated separately");
end UnsteadyVortexLatticeTests;
