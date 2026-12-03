// SPDX-License-Identifier: Apache-2.0
within Trainer;
impure function writeWake "Record impulsive startup on the trimmed wing and tail lattice"
  input String fileName;
  input Real panels[:,4,3],air[size(panels,1),3],v[3],speed;
  input Integer nextPanel[size(panels,1)],trailing[:],ages;
  input Boolean finalOnly=false;
protected
  Integer n=size(panels,1),ns=size(trailing,1),rows=0;
  Real dt,areaNormal[3],wake[ns,ages,4,3]=zeros(ns,ages,4,3),strength[ns,ages]=zeros(ns,ages);
  Real effective[n,3],transient[n,3],deltaForce[n,3],prior[n]=zeros(n);
algorithm
  dt:=0.85/speed;
  for k in 1:ages loop
    (transient,deltaForce,effective,prior,wake,strength,rows):=Rumoca.CFD.UnsteadyVortexLattice.advance(
      panels,nextPanel,trailing,air,v,prior,wake,strength,rows,dt,density=1.0555);
    assert(rows==k,"Rejected UVLM wake state");
    if not finalOnly or k==ages then
      for j in 1:n loop
        areaNormal:=0.5*cross(panels[j,3,:]-panels[j,1,:],panels[j,4,:]-panels[j,2,:]);
        writeRow(fileName,"uvlm",{k,j,k*dt,transient[j,:]*areaNormal/(areaNormal*areaNormal)});
      end for;
      for j in 1:ns loop
        for age in 1:rows loop
          writeRow(fileName,"wake",cat(1,{k,strength[j,age]},wake[j,age,1,:],wake[j,age,2,:],wake[j,age,3,:],wake[j,age,4,:]));
        end for;
      end for;
    end if;
  end for;
end writeWake;
