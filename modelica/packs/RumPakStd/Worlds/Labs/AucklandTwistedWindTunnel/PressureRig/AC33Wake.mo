within RumPakStd.Worlds.Labs.AucklandTwistedWindTunnel.PressureRig;
model AC33Wake "One startup step of the coupled AC33 unsteady ring lattice"
  import U=Rumoca.CFD.UnsteadyVortexLattice;
  constant Integer n=40, strips=10, ages=12;
  input Real corners[n,4,3],wire[8],jet(start=7.284);
  input Real oldGamma[n],oldWake[strips,ages,4,3],oldStrength[strips,ages],oldRows;
  output Real gamma[n],wake[strips,ages,4,3],strength[strips,ages],rows,stepTime(unit="s");
protected
  function advance
    input Real corners[40,4,3],air[40,3],jet,oldGamma[40],oldWake[10,12,4,3],oldStrength[10,12],oldRows,dt;
    output Real gamma[40],wake[10,12,4,3],strength[10,12],rows;
  protected
    Integer usedRows;
    Real force[40,3],unsteadyForce[40,3],effective[40,3];
  algorithm
    (force,unsteadyForce,effective,gamma,wake,strength,usedRows):=U.advance(corners,
      {if mod(i,4)==0 then 0 else i+1 for i in 1:40},{4*j for j in 1:10},
      air,{jet,0,0},oldGamma,oldWake,oldStrength,integer(oldRows),dt,.025,fill(true,40));
    rows:=usedRows;
  end advance;
  Real air[n,3];
equation
  stepTime=.30/max(.1,jet);
  air=TwistWires.panelAir(corners,jet,wire);
  (gamma,wake,strength,rows)=advance(corners,air,jet,oldGamma,oldWake,oldStrength,oldRows,stepTime);
end AC33Wake;
