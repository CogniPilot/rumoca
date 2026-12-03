// SPDX-License-Identifier: Apache-2.0
within Trainer;
impure function writeMeshSlice "Export fluid-cell sections at span station +1.65 m, optionally with solved speed"
  input String fileName,tag;
  input Rumoca.Meshing.PolyMesh mesh;
  input Real velocity[:,3]=zeros(0,3);
protected
  Real area[:,3],fc[:,3],volume[:],cc[:,3],width,cell[5];
algorithm
  (area,fc,volume,cc):=Rumoca.CFD.FiniteVolume.geometry(mesh.nCells,mesh.owner,mesh.neighbour,mesh.first,mesh.corners,mesh.points);
  for i in 1:mesh.nCells loop
    width:=(volume[i]/(0.90*0.75*0.625))^(1/3);
    if abs(cc[i,2]-1.65)<0.375*width then
      cell:={cc[i,1],1.65,cc[i,3],0.90*width,0.625*width};
      if size(velocity,1)>0 then
        writeRow(fileName,tag,cat(1,cell,{sqrt(velocity[i,:]*velocity[i,:])}));
      else
        writeRow(fileName,tag,cell);
      end if;
    end if;
  end for;
end writeMeshSlice;
