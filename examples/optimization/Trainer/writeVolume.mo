// SPDX-License-Identifier: Apache-2.0
within Trainer;
impure function writeVolume "March laminar incompressible momentum on the common geometry and export a span station"
  input String fileName;
  input Real x[:],tail,v[3];
  input Integer steps,levels;
protected
  Rumoca.Meshing.PolyMesh mesh;
  Real u[:,3],flux[:],imbalance,courant,dt,area[:,3],fc[:,3],volume[:],cc[:,3],width;
  Integer internalCount,wallCount,openCount,iterations;
algorithm
  mesh:=volumeMesh(x,tail,levels);
  internalCount:=sum({if mesh.neighbour[f]>0 then 1 else 0 for f in 1:mesh.nFaces});
  wallCount:=sum({if mesh.patch[f]==7 then 1 else 0 for f in 1:mesh.nFaces});
  openCount:=mesh.nFaces-internalCount-wallCount;
  assert(wallCount>0 and steps>=1,"Need a resolved aircraft wall and a transient advance");
  dt:=0.0007/2^levels;
  (u,flux,imbalance,courant,iterations):=Rumoca.CFD.FiniteVolume.fixedBoundaryFlow(mesh.nCells,mesh.owner,
    mesh.neighbour,mesh.first,mesh.corners,mesh.points,mesh.patch,{false,false,false,false,false,false,true},
    {v for p in 1:7},1.7e-5,v,dt,1e-5,steps,3000,internalCount,wallCount,openCount);
  (area,fc,volume,cc):=Rumoca.CFD.FiniteVolume.geometry(mesh.nCells,mesh.owner,mesh.neighbour,mesh.first,mesh.corners,mesh.points);
  writeRow(fileName,"ns",{mesh.nCells,wallCount,dt*steps,imbalance,courant,iterations});
  for i in 1:mesh.nCells loop
    width:=(volume[i]/(0.90*0.75*0.625))^(1/3);
    if abs(cc[i,2]-1.65)<0.375*width then
      writeRow(fileName,"cell",{cc[i,1],1.65,cc[i,3],0.90*width,0.625*width,sqrt(u[i,:]*u[i,:])});
    end if;
  end for;
end writeVolume;
