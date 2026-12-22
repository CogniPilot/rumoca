within RumPakStd.Worlds.Labs.AucklandTwistedWindTunnel.PressureRig;
model AC33Lattice
  parameter Integer n=40;
  input Real corners[n,4,3],wire[8];
  input Real jet(start=7.284);
  output Real force[n,3],effective[n,3],gamma[n];
protected
  Real air[n,3];
equation
  air=TwistWires.panelAir(corners,jet,wire);
  (force,effective,gamma)=Rumoca.CFD.VortexLattice.solve(corners,air,{1,0,0},fill(true,n));
end AC33Lattice;
