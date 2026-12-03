// SPDX-License-Identifier: Apache-2.0
within Trainer;
impure function writeGridSlice "Intersect classified Cartesian leaves before allocating face topology"
  input String fileName;
  input Real x[:],tail,bend[:];
  input Integer levels;
protected
  Integer fluid[:,:,:],width[:,:,:],cells,j,h;
  Real spacing[3]=(domainHi-domainLo)./(baseGrid*integer(2^levels));
algorithm
  (fluid,width,cells):=classifyVolume(x,tail,levels,bend);
  j:=1+integer((1.65-domainLo[2])/spacing[2]);
  for k in 1:size(fluid,3) loop
    for i in 1:size(fluid,1) loop
      h:=width[i,j,k];
      if fluid[i,j,k]>0 and mod(i-1,h)==0 and mod(k-1,h)==0 then
        writeRow(fileName,"frameCell",{domainLo[1]+(i-1+h/2)*spacing[1],1.65,domainLo[3]+(k-1+h/2)*spacing[3],h*spacing[1],h*spacing[3]});
      end if;
    end for;
  end for;
end writeGridSlice;
