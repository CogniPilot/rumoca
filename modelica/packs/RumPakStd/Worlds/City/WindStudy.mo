within RumPakStd.Worlds.City;
model WindStudy "Offline pressure projection of wind through the City junction"
  parameter String surfacePath="cityWind/buildings.stl";
  parameter String meshDirectory="cityWind/constant/polyMesh";
  parameter String fieldFile="cityWind/velocity.csv";
  parameter Real inlet[3](each unit="m/s")={2.5,3.5,0};
  final parameter Integer cells(fixed=false);
protected
  impure function writeField
    input String surfacePath,meshDirectory,fieldFile;
    input Real inlet[3];
    output Integer cells;
  protected
    constant Boolean walls[7]={false,false,false,false,true,false,true};
    Integer internalCount=0,wallCount=0,openCount=0,iterations;
    Real imbalance,courant;
    Rumoca.Meshing.PolyMesh mesh;
    Real velocity[:,3],flux[:],area[:,3],faceCentre[:,3],volume[:],centre[:,3];
  algorithm
    (mesh,,):=Rumoca.Meshing.buildSTL(surfacePath,{-84,-66,-0.05},{84,66,60},{28,22,20},
      levels=0,snapFraction=0,cacheDirectory="");
    cells:=mesh.nCells;
    for f in 1:mesh.nFaces loop
      if mesh.neighbour[f]>0 then
        internalCount:=internalCount+1;
      elseif walls[mesh.patch[f]] then
        wallCount:=wallCount+1;
      else
        openCount:=openCount+1;
      end if;
    end for;
    (velocity,flux,imbalance,courant,iterations):=Rumoca.CFD.FiniteVolume.fixedBoundaryFlow(
      cells,mesh.owner,mesh.neighbour,mesh.first,mesh.corners,mesh.points,mesh.patch,
      walls,fill(inlet,7),1.5e-5,inlet,0.1,1e-4,0,1200,internalCount,wallCount,openCount);
    (area,faceCentre,volume,centre):=Rumoca.CFD.FiniteVolume.geometry(
      cells,mesh.owner,mesh.neighbour,mesh.first,mesh.corners,mesh.points);
    Rumoca.Meshing.writePolyMesh(meshDirectory,mesh,{"west","east","south","north","ground","top","buildings"},
      {"patch","patch","patch","patch","wall","patch","wall"});
    Modelica.Utilities.Streams.print("east,north,height,u,v,w",fieldFile);
    for c in 1:cells loop
      Modelica.Utilities.Streams.print(
        String(centre[c,1])+","+String(centre[c,2])+","+String(centre[c,3])+","+
        String(velocity[c,1],significantDigits=9)+","+String(velocity[c,2],significantDigits=9)+","+
        String(velocity[c,3],significantDigits=9),fieldFile);
    end for;
    Modelica.Utilities.Streams.print("City wind: "+String(cells)+" cells, "+String(iterations)+
      " pressure iterations, net outflow L2 residual "+String(imbalance,significantDigits=6)+" m3/s");
  end writeField;
initial algorithm
  cells:=writeField(surfacePath,meshDirectory,fieldFile,inlet);
  annotation(experiment(StopTime=0),Documentation(info="<html><p>Creates a three-dimensional finite-volume
    mesh around the building surface exported from the City GLB and writes cell-centred velocity
    after the initial pressure projection. This study uses a flat ground surface and prescribed uniform outer wind. Run from a fresh
    output directory. It resolves flow deflection around the blocks and over their roofs.</p></html>"));
end WindStudy;
